"""Exercise the comparison protocol with synthetic values, without running a binary."""

import json
import tarfile
from decimal import Decimal
from types import SimpleNamespace

import pytest

from .fixtures import standalone_ots as stock


def test_template_requires_one_input():
    """Template edits must fill exactly one field even for multiline amounts."""
    template = "Title:  US Federal 1040\nStatus Single\nL1a\n ;\n"
    assert stock.render(template, "Married/Joint", {"L1a": 7}).endswith(
        "Status Married/Joint\nL1a 7 ;\n"
    )
    for broken in (template.replace("L1a", "L1b"), template + "L1a ;"):
        with pytest.raises(ValueError, match="template match"):
            stock.render(broken, "Single", {"L1a": 7})


@pytest.mark.parametrize(
    "line", ["", "L24 = 0.00\nL24 = 0.00", "L24 = NaN", "L24 = 1.00x"]
)
def test_ambiguous_or_missing_line_is_never_zero(line):
    """Only a single complete monetary value can participate in comparison."""
    with pytest.raises(ValueError, match="L24"):
        stock.parse(f"Status = Single (1)\n{line}", "Single", {}, ("L24",))


def test_verify_echoed_inputs():
    """A successful process may still have ignored an input."""
    output = "Status = Single (1)\nL2b = 0.00\nL24 = 1.00  Total Tax"
    with pytest.raises(ValueError, match="status mismatch"):
        stock.parse(output, "Married/Sep", {}, ("L24",))
    with pytest.raises(ValueError, match="input mismatch"):
        stock.parse(output, "Single", {"L2b": 250}, ("L24",))
    assert stock.parse(output, "Single", {"L2b": 0}, ("L24",)) == {"L24": Decimal(1)}


def test_comparison_preserves_both_sides_and_fails_on_one_cent(monkeypatch, capsys):
    """Check transfer integrity and the mismatch exit code with fake programs."""
    forms = {"1040": "1040", "8959": "8959", "8960": "8960"}
    carry = 5

    def fake_form(form, status, amounts, *lines):
        if form == "8959":
            assert amounts == {"L1": 10}
            return {"L18": Decimal(2)}
        if form == "8960":
            assert amounts == {"L1": 1, "L13": 11}
            return {"L17": Decimal(3)}
        assert amounts == {"L1a": 10, "L2b": 1, "S2_11": 2, "S2_12": 3}
        return {"L11a": 11, "L15": 9, "L23": carry, "L24": Decimal("6.00")}

    def fake_evaluate(*, backend, **inputs):
        assert backend == "graph"
        return SimpleNamespace(
            federal_adjusted_gross_income=11,
            federal_taxable_income=9,
            federal_total_tax=6.01,
            federal_niit=3,
            federal_additional_medicare_tax=2,
        )

    monkeypatch.setattr(stock, "run_form", fake_form)
    monkeypatch.setattr(stock, "evaluate_return", fake_evaluate)
    row = stock.compare(forms, "Single", 10, 1)
    assert row["differences"] == ["federal_total_tax"]
    assert row["ots"]["federal_total_tax"] == 6
    assert row["graph"]["federal_total_tax"] == Decimal("6.01")
    carry = 2
    with pytest.raises(ValueError, match="Schedule 2"):
        stock.compare(forms, "Single", 10, 1)

    monkeypatch.setattr(stock, "prepare", lambda directory: forms)

    def record_case(selected, status, wages, interest):
        assert selected is forms
        return {**row, "inputs": [status, wages, interest]}

    monkeypatch.setattr(stock, "compare", record_case)
    assert stock.main() == 1
    cases = json.loads(capsys.readouterr().out)["cases"]
    assert len(cases) == 70
    assert cases[0]["differences"] == ["federal_total_tax"]
    assert {tuple(case["inputs"]) for case in cases} == {
        (status, amount - interest, interest)
        for status, seam in (
            ("Single", 115750),
            ("Married/Sep", 115750),
            ("Married/Joint", 131500),
            ("Widow(er)", 131500),
            ("Head_of_House", 123625),
        )
        for amount in (50000, 100000, seam - 1, seam, seam + 1, 180000, 350000)
        for interest in (0, 250)
    }


def test_upstream_templates():
    """Check the real input grammar on every platform without executing OTS."""
    amounts = {
        "8959": {"L1": 10},
        "8960": {"L1": 1, "L13": 11},
        "1040": {"L1a": 10, "L2b": 1, "S2_11": 2, "S2_12": 3},
    }
    with tarfile.open(stock.ARCHIVE) as archive:
        for form, (_, folder) in stock.FORMS.items():
            source = archive.extractfile(
                f"{stock.RELEASE}/tax_form_files/{folder}/{folder}_template.txt"
            )
            assert source is not None
            filled = stock.render(
                source.read().decode("ascii"), "Married/Sep", amounts[form]
            )
            assert "Status Married/Sep " in filled
            for line, value in amounts[form].items():
                assert f"\n{line} {value} ;" in filled
            if form == "8960":
                assert "Entity Individual " in filled

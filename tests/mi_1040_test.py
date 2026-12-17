"""Michigan MI-1040 input handling; values are in state_official_batch2/mi.py.

MI-1040 2024 and 2025: line 9a counts the filer, the spouse on a joint return
and each dependent; line 13 is "Subtractions from Schedule 1, line 31".
"""

import pytest

from tenforty import evaluate_return
from tenforty.models import UnsupportedInputError
from tenforty.state_facts import MI

pytestmark = pytest.mark.requires_graph

EXEMPTION = {2024: 5_600, 2025: 5_800}


def _mi(year, **inputs):
    return evaluate_return(
        year=year, state="MI", w2_income=100_000, backend="graph", **inputs
    )


@pytest.mark.parametrize("year", EXEMPTION)
@pytest.mark.parametrize(
    "status,persons",
    [
        ("Single", 1),
        ("Married/Joint", 2),
        ("Married/Sep", 1),
        ("Head_of_House", 1),
        ("Widow(er)", 1),
    ],
)
def test_line_9a_counts_persons(year, status, persons):
    """Filing status and num_dependents set the exemption count."""
    result = _mi(year, filing_status=status, num_dependents=3)
    assert result.state_taxable_income == 100_000 - (persons + 3) * EXEMPTION[year]


@pytest.mark.parametrize("year", EXEMPTION)
@pytest.mark.parametrize("flag", ["filer_65_or_older", "spouse_65_or_older"])
def test_age_65_requires_the_line_13_total(year, flag):
    """The deduction starts at 67, so a 65+ flag cannot decide it."""
    with pytest.raises(UnsupportedInputError, match="starts at 67"):
        _mi(year, filing_status="Married/Joint", **{flag: True})


@pytest.mark.parametrize("year", EXEMPTION)
@pytest.mark.parametrize("subtractions", [0, 14_400])
def test_line_13_total_is_subtracted(year, subtractions):
    """Line 14 is AGI less the supplied line 13, with or without an age flag."""
    facts = MI(subtractions=subtractions)
    expected = 100_000 - subtractions - EXEMPTION[year]
    for flag in (True, False):
        result = _mi(year, filer_65_or_older=flag, state_facts=facts)
        assert result.state_taxable_income == expected

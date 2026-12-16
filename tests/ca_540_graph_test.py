"""California Form 540 on the graph: inputs it refuses and assumptions it reports."""

import pytest

from tenforty import evaluate_return, state_facts
from tenforty.models import UnsupportedInputError

pytestmark = pytest.mark.requires_graph

YEARS = (2024, 2025)
SEPARATE_SPOUSE_ASSUMPTION = "ca.itemized_deductions.separate_spouse_consistent"


def _graph(year, status, **inputs):
    return evaluate_return(
        year=year,
        state="CA",
        filing_status=status,
        backend="graph",
        **({"w2_income": 90_000} | inputs),
    )


@pytest.mark.parametrize("year", YEARS)
def test_separate_return_refuses_the_spouse_senior_box(year):
    """Line 9 does not say whether a separate return claims the spouse's credit."""
    with pytest.raises(UnsupportedInputError, match="spouse_65_or_older"):
        _graph(year, "Married/Sep", spouse_65_or_older=True)
    _graph(year, "Married/Sep", spouse_65_or_older=False)


@pytest.mark.parametrize("year", YEARS)
def test_joint_return_counts_each_senior_box(year):
    """Line 9: each spouse 65 or older adds one credit on a joint return."""
    none = _graph(year, "Married/Joint").state_total_tax
    one = _graph(year, "Married/Joint", filer_65_or_older=True).state_total_tax
    both = _graph(
        year, "Married/Joint", filer_65_or_older=True, spouse_65_or_older=True
    ).state_total_tax
    credit = {2024: 149, 2025: 153}[year]
    assert (none - one, one - both) == (credit, credit)


@pytest.mark.parametrize("year", YEARS)
def test_separate_return_reports_the_consistent_election_assumption(year):
    """Booklet line 18: separate spouses must make the same election."""
    separate = _graph(
        year, "Married/Sep", state_facts=state_facts.CA(itemized_deductions=3_000)
    )
    assert SEPARATE_SPOUSE_ASSUMPTION in {
        assumption.id for assumption in separate.assumptions
    }
    single = _graph(
        year, "Single", state_facts=state_facts.CA(itemized_deductions=3_000)
    )
    assert SEPARATE_SPOUSE_ASSUMPTION not in {
        assumption.id for assumption in single.assumptions
    }


@pytest.mark.parametrize("year", YEARS)
def test_incentive_stock_options_need_the_california_amt(year):
    """California's own AMT (Schedule P) is not computed, so ISO gains need it."""
    with pytest.raises(UnsupportedInputError, match="alternative_minimum_tax"):
        _graph(year, "Single", incentive_stock_option_gains=300_000)


@pytest.mark.parametrize("year", YEARS)
def test_an_explicit_zero_california_amt_is_supplied(year):
    """Zero is a supplied Schedule P result, not a missing one."""
    without = _graph(year, "Single")
    with_iso = _graph(
        year,
        "Single",
        incentive_stock_option_gains=300_000,
        state_facts=state_facts.CA(alternative_minimum_tax=0),
    )
    assert with_iso.state_total_tax == without.state_total_tax


@pytest.mark.parametrize("year", YEARS)
def test_a_supplied_california_amt_reaches_line_64(year):
    """Form 540 line 64 adds line 61 to the regular tax."""
    without = _graph(year, "Single")
    amt = _graph(
        year,
        "Single",
        incentive_stock_option_gains=300_000,
        state_facts=state_facts.CA(alternative_minimum_tax=1_234),
    )
    assert amt.state_total_tax == without.state_total_tax + 1_234


def test_the_california_amt_is_nonnegative():
    """Schedule P line 26 is never negative."""
    with pytest.raises(ValueError):
        state_facts.CA(alternative_minimum_tax=-1)


# docs/validation/derivations/ca-2024-2025-schedule-ca-columns.md: Form 540
# lines 14, 16 and 17 from the Schedule CA (540) Part I line 27 column totals.
SCHEDULE_CA_COLUMN_CASES = [
    (2025, "Single", 80_000, 6_000, 0, {}, (6_000, 0, 74_000)),
    (2025, "Single", 80_000, 0, 9_000, {}, (0, 9_000, 89_000)),
    (
        2024,
        "Married/Joint",
        150_000,
        20_000,
        4_000,
        {"num_dependents": 1},
        (20_000, 4_000, 134_000),
    ),
    (2025, "Single", 252_202, 0, 100_000, {}, (0, 100_000, 352_202)),
    (
        2025,
        "Head_of_House",
        60_000,
        -2_500,
        0,
        {"num_dependents": 1},
        (0, 2_500, 62_500),
    ),
    (2024, "Single", 40_000, 50_000, 0, {}, (50_000, 0, -10_000)),
    (2024, "Single", 90_000, 0, -3_000, {}, (3_000, 0, 87_000)),
]


@pytest.mark.parametrize(
    ("year", "status", "wages", "column_b", "column_c", "extra", "lines"),
    SCHEDULE_CA_COLUMN_CASES,
)
def test_schedule_ca_columns_transfer_to_lines_14_and_16(
    year, status, wages, column_b, column_c, extra, lines
):
    """Line 27 totals move to lines 14 and 16, a negative one to the other line.

    California AGI (line 17) is line 13 less line 14 plus line 16, and can be
    negative (A6).
    """
    *_, line_17 = lines
    result = _graph(
        year,
        status,
        **{**extra, "w2_income": wages},
        state_facts=state_facts.CA(
            income_subtractions=column_b, income_additions=column_c
        ),
    )
    assert result.state_adjusted_gross_income == line_17

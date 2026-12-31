"""State returns report tax-exempt interest they did not add to state income."""

import pytest

import tenforty
from tenforty import state_facts
from tests.fixtures import ots_reference

pytestmark = pytest.mark.requires_graph

RECORD = "state.tax_exempt_interest.not_added"


def _ids(result):
    return [record.id for record in result.assumptions]


def _evaluate(state, **inputs):
    return ots_reference.evaluate_return(
        year=2025, state=state, w2_income=60_000, **inputs
    )


@pytest.mark.parametrize(
    ("state", "backend"),
    [
        ("WI", "graph"),
        pytest.param("OR", "ots", marks=pytest.mark.requires_ots),
        pytest.param("CA", "ots", marks=pytest.mark.requires_ots),
    ],
)
@pytest.mark.requires_ots_reference
def test_reported_without_changing_any_figure(state, backend):
    """Both engines report it, and compute what they computed without it.

    Oregon graph returns, which these cases used until 2026-12-18, now require
    state_facts.OR.taxable_exempt_interest (see the test below); Wisconsin is
    a graph state without the fact yet.
    """
    unvalidated = {"allow_unvalidated": True} if backend == "graph" else {}
    without = _evaluate(state, backend=backend, **unvalidated)
    with_interest = _evaluate(
        state, backend=backend, tax_exempt_interest=5_000, **unvalidated
    )
    assert RECORD not in _ids(without)
    assert _ids(with_interest).count(RECORD) == 1
    assert with_interest.total_tax == without.total_tax
    assert with_interest.state_total_tax == without.state_total_tax


@pytest.mark.parametrize(
    ("state", "interest"),
    [("TX", 5_000), (None, 5_000), ("OR", 0)],
    ids=["no-income-tax", "federal-only", "zero-interest"],
)
def test_nothing_to_report(state, interest):
    """No state income tax, no state return, or no interest."""
    result = _evaluate(state, backend="graph", tax_exempt_interest=interest)
    assert RECORD not in _ids(result)


@pytest.mark.parametrize("backend", ["graph", "auto"])
def test_oregon_graph_requires_its_addition_instead(backend):
    """Oregon taxes other states' bond interest (Schedule OR-ASC code 158)."""
    with pytest.raises(tenforty.UnsupportedInputError, match="taxable_exempt_interest"):
        _evaluate("OR", backend=backend, tax_exempt_interest=5_000)
    supplied = _evaluate(
        "OR",
        backend=backend,
        tax_exempt_interest=5_000,
        state_facts=state_facts.OR(taxable_exempt_interest=0),
    )
    assert RECORD not in _ids(supplied)


def test_batch_reports_by_row():
    """Each batch row carries its own record."""
    frame = ots_reference.evaluate_returns(
        year=2025,
        state=["WI", "TX", "WI"],
        w2_income=[60_000.0] * 3,
        tax_exempt_interest=[5_000.0, 5_000.0, 0.0],
        backend="graph",
        mode="zip",
        allow_unvalidated=True,
    )
    reported = [
        any(RECORD in record for record in row)
        for row in frame["assumptions"].to_list()
    ]
    assert reported == [True, False, False]


@pytest.mark.parametrize(
    ("supplied", "reported"), [({}, True), ({"addition": 0}, False)]
)
def test_a_supplied_addition_fact_suppresses_the_record(
    monkeypatch, supplied, reported
):
    """An explicit zero settles the addition as much as an amount does."""
    monkeypatch.setitem(state_facts.TAX_EXEMPT_ADDITION_FACTS, "OR", "addition")
    row = state_facts.FactRow(2025, "OR", "Single", "graph")
    record = state_facts.state_tax_exempt_interest_assumption(
        row, supplied, {"tax_exempt_interest": 5_000.0}
    )
    assert (record is not None) == reported


@pytest.mark.parametrize(
    ("supplied", "reported"),
    [
        ({}, True),
        ({"taxable_exempt_interest": 0}, False),
        ({"taxable_exempt_interest": 800}, False),
    ],
)
def test_pennsylvania_taxable_exempt_interest_fact_suppresses_the_record(
    supplied, reported
):
    """Pennsylvania supplies its own addition, so the generic record steps aside."""
    row = state_facts.FactRow(2025, "PA", "Single", "graph")
    record = state_facts.state_tax_exempt_interest_assumption(
        row, supplied, {"tax_exempt_interest": 5_000.0}
    )
    assert (record is not None) == reported


@pytest.mark.parametrize("year", [2024, 2025])
def test_virginia_taxable_exempt_interest_fact_suppresses_the_record(year):
    """Virginia adds other states' bond interest itself (Schedule ADJ line 1)."""
    row = state_facts.FactRow(year, "VA", "Single", "graph")
    for supplied, reported in (
        ({}, True),
        ({"taxable_exempt_interest": 0}, False),
        ({"taxable_exempt_interest": 800}, False),
    ):
        record = state_facts.state_tax_exempt_interest_assumption(
            row, supplied, {"tax_exempt_interest": 5_000.0}
        )
        assert (record is not None) == reported
    result = ots_reference.evaluate_return(
        year=year,
        state="VA",
        w2_income=60_000,
        tax_exempt_interest=5_000,
        state_facts=state_facts.VA(taxable_exempt_interest=800),
        backend="graph",
    )
    assert RECORD not in _ids(result)


@pytest.mark.parametrize(
    ("supplied", "reported"),
    [
        ({}, True),
        ({"taxable_exempt_interest": 0}, False),
        ({"taxable_exempt_interest": 800}, False),
    ],
)
def test_massachusetts_taxable_exempt_interest_fact_suppresses_the_record(
    supplied, reported
):
    """Massachusetts supplies its own Schedule B part, so the record steps aside."""
    row = state_facts.FactRow(2025, "MA", "Single", "graph")
    record = state_facts.state_tax_exempt_interest_assumption(
        row, supplied, {"tax_exempt_interest": 5_000.0}
    )
    assert (record is not None) == reported


def test_massachusetts_graph_return_reports_only_its_own_fact_reading():
    """Graph MA requires and adds the other-state part; no generic record."""
    result = _evaluate(
        "MA",
        backend="graph",
        tax_exempt_interest=5_000,
        state_facts=state_facts.MA(taxable_exempt_interest=0),
    )
    assert RECORD not in _ids(result)


@pytest.mark.parametrize("year", [2024, 2025])
def test_california_taxable_exempt_interest_fact_suppresses_the_record(year):
    """California adds other states' bond interest itself (Schedule CA line 2)."""
    assert state_facts.TAX_EXEMPT_ADDITION_FACTS["CA"] == "taxable_exempt_interest"
    row = state_facts.FactRow(year, "CA", "Single", "graph")
    for supplied, reported in (
        ({}, True),
        ({"taxable_exempt_interest": 0}, False),
        ({"taxable_exempt_interest": 800}, False),
    ):
        record = state_facts.state_tax_exempt_interest_assumption(
            row, supplied, {"tax_exempt_interest": 5_000.0}
        )
        assert (record is not None) == reported
    without = ots_reference.evaluate_return(
        year=year,
        state="CA",
        w2_income=60_000,
        backend="graph",
        state_facts=state_facts.CA(state_wages=60_000),
    )
    result = ots_reference.evaluate_return(
        year=year,
        state="CA",
        w2_income=60_000,
        tax_exempt_interest=5_000,
        state_facts=state_facts.CA(taxable_exempt_interest=800, state_wages=60_000),
        backend="graph",
    )
    assert RECORD not in _ids(result)
    assert (
        result.state_adjusted_gross_income - without.state_adjusted_gross_income == 800
    )


@pytest.mark.parametrize("year", [2024, 2025])
def test_arizona_taxable_exempt_interest_fact_suppresses_the_record(year):
    """Arizona adds other states' bond interest itself (Form 140 line 15)."""
    row = state_facts.FactRow(year, "AZ", "Single", "graph")
    for supplied, reported in (
        ({}, True),
        ({"taxable_exempt_interest": 0}, False),
        ({"taxable_exempt_interest": 800}, False),
    ):
        record = state_facts.state_tax_exempt_interest_assumption(
            row, supplied, {"tax_exempt_interest": 5_000.0}
        )
        assert (record is not None) == reported
    result = ots_reference.evaluate_return(
        year=year,
        state="AZ",
        w2_income=60_000,
        tax_exempt_interest=5_000,
        state_facts=state_facts.AZ(taxable_exempt_interest=800),
        backend="graph",
    )
    assert RECORD not in _ids(result)


@pytest.mark.parametrize("year", [2024, 2025])
def test_indiana_taxable_exempt_interest_fact_suppresses_the_record(year):
    """Indiana adds back other states' post-2011 bond interest (Schedule 1 line 3)."""
    assert state_facts.TAX_EXEMPT_ADDITION_FACTS["IN"] == "taxable_exempt_interest"
    row = state_facts.FactRow(year, "IN", "Single", "graph")
    for supplied, reported in (
        ({}, True),
        ({"taxable_exempt_interest": 0}, False),
        ({"taxable_exempt_interest": 800}, False),
    ):
        record = state_facts.state_tax_exempt_interest_assumption(
            row, supplied, {"tax_exempt_interest": 5_000.0}
        )
        assert (record is not None) == reported
    facts = state_facts.IN(county_code=0, rent_paid=0)
    without = ots_reference.evaluate_return(
        year=year, state="IN", w2_income=60_000, backend="graph", state_facts=facts
    )
    result = ots_reference.evaluate_return(
        year=year,
        state="IN",
        w2_income=60_000,
        tax_exempt_interest=5_000,
        state_facts=state_facts.IN(
            county_code=0, rent_paid=0, taxable_exempt_interest=800
        ),
        backend="graph",
    )
    assert RECORD not in _ids(result)
    assert (
        result.state_adjusted_gross_income - without.state_adjusted_gross_income == 800
    )

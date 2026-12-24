"""California Form 540 on the graph: inputs it refuses and assumptions it reports."""

import pytest

from tenforty import state_facts
from tenforty.backends import GraphBackend
from tenforty.models import Assumption, TaxReturnInput, UnsupportedInputError
from tests.fixtures.ots_reference import evaluate_return, evaluate_returns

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


WAGES_ASSUMPTION = "ca.schedule_ca.line_1.federal_wages"
US_INTEREST_ASSUMPTION = "ca.schedule_ca.line_2.us_obligation_interest_taxed"
AMT_ASSUMPTION = "ca.schedule_p.alternative_minimum_tax_not_computed"
RENTERS_ASSUMPTION = "ca.form_540.line_46.renters_credit_not_claimed"
# Nonrefundable Renter's Credit Qualification Record, question 2 (2024 and
# 2025 Form 540 booklets): single or married/RDP filing separately, and the
# other statuses.
RENTERS_LIMITS = {2024: (52_421, 104_842), 2025: (53_994, 107_988)}


def _ids(result):
    return {record.id for record in result.assumptions}


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("inputs", "field", "criterion"),
    [
        (
            {"schedule_1_income": 1_000},
            "taxable_other_income",
            "state.schedule_1_income.federal_amount",
        ),
        (
            {"schedule_1_income": -1_000},
            "taxable_other_income",
            "state.schedule_1_income.federal_amount",
        ),
        (
            {"tax_exempt_interest": 1_000},
            "taxable_exempt_interest",
            "state.tax_exempt_interest.federal_amount",
        ),
    ],
)
def test_federal_aggregates_need_the_california_part(year, inputs, field, criterion):
    """The error names the fact and says 0 is allowed; 0 then computes."""
    with pytest.raises(UnsupportedInputError, match=field) as refused:
        _graph(year, "Single", **inputs)
    assert "explicit zero" in str(refused.value)
    condition = next(
        condition
        for descriptor in state_facts.available("CA", year)
        if descriptor.name == field
        for condition in descriptor.required_when
    )
    assert condition.id == criterion
    _graph(year, "Single", **inputs, state_facts=state_facts.CA(**{field: 0}))


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("inputs", "facts"),
    [
        ({"schedule_1_income": 1_000}, {"taxable_other_income": 1_001}),
        ({"schedule_1_income": -1_000}, {"taxable_other_income": 1}),
        ({"tax_exempt_interest": 1_000}, {"taxable_exempt_interest": 1_001}),
    ],
)
def test_the_california_part_is_bounded_by_the_federal_amount(year, inputs, facts):
    """At most a positive schedule_1_income, or tax_exempt_interest."""
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        _graph(year, "Single", **inputs, state_facts=state_facts.CA(**facts))


@pytest.mark.parametrize("year", YEARS)
def test_schedule_ca_entries_move_california_agi(year):
    """The exempt part of other income leaves line 17; the taxed parts enter it."""
    base = _graph(year, "Single").state_adjusted_gross_income
    exempt = _graph(
        year,
        "Single",
        schedule_1_income=1_000,
        state_facts=state_facts.CA(taxable_other_income=300),
    )
    interest = _graph(
        year,
        "Single",
        tax_exempt_interest=1_000,
        state_facts=state_facts.CA(taxable_exempt_interest=400),
    )
    loss = _graph(
        year,
        "Single",
        schedule_1_income=-1_000,
        state_facts=state_facts.CA(taxable_other_income=0),
    )
    higher = _graph(year, "Single", state_facts=state_facts.CA(state_wages=92_500))
    lower = _graph(year, "Single", state_facts=state_facts.CA(state_wages=89_000))
    assert exempt.state_adjusted_gross_income - base == 300
    assert interest.state_adjusted_gross_income - base == 400
    assert loss.state_adjusted_gross_income - base == -1_000
    assert higher.state_adjusted_gross_income - base == 2_500
    assert lower.state_adjusted_gross_income - base == -1_000


@pytest.mark.parametrize("year", YEARS)
def test_wages_reading_is_reported_until_box_16_is_given(year):
    """Absent state_wages, box 1 is taken and reported; given, it is not."""
    assert WAGES_ASSUMPTION in _ids(_graph(year, "Single"))
    assert WAGES_ASSUMPTION not in _ids(
        _graph(year, "Single", state_facts=state_facts.CA(state_wages=90_000))
    )


@pytest.mark.parametrize("year", YEARS)
def test_us_obligation_interest_is_reported_with_interest(year):
    """Schedule CA line 2 column B is not taken (tenforty-s48h.91)."""
    assert US_INTEREST_ASSUMPTION not in _ids(_graph(year, "Single"))
    assert US_INTEREST_ASSUMPTION in _ids(_graph(year, "Single", taxable_interest=500))


@pytest.mark.parametrize("year", YEARS)
def test_california_itemizer_is_told_about_schedule_p(year):
    """Itemizing on California without line 61 reports that AMT was taken as 0."""
    itemizing = _graph(
        year,
        "Single",
        state_and_local_taxes=20_000,
        state_facts=state_facts.CA(itemized_deductions=30_000),
    )
    settled = _graph(
        year,
        "Single",
        state_and_local_taxes=20_000,
        state_facts=state_facts.CA(
            itemized_deductions=30_000, alternative_minimum_tax=0
        ),
    )
    assert AMT_ASSUMPTION in _ids(itemizing)
    assert AMT_ASSUMPTION not in _ids(settled)
    assert AMT_ASSUMPTION not in _ids(_graph(year, "Single"))


def _renters(year, status, wages, backend="graph"):
    return evaluate_return(
        year=year, state="CA", filing_status=status, w2_income=wages, backend=backend
    )


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("status", "limit_index"),
    [("Single", 0), ("Married/Sep", 0), ("Married/Joint", 1), ("Head_of_House", 1)],
)
@pytest.mark.parametrize(
    "backend", ["graph", pytest.param("ots", marks=pytest.mark.requires_ots)]
)
def test_renters_credit_is_reported_up_to_the_agi_limit(
    year, status, limit_index, backend
):
    """Reported at California AGI at the limit, not a dollar above it."""
    limit = RENTERS_LIMITS[year][limit_index]
    at_limit = _renters(year, status, limit, backend)
    above = _renters(year, status, limit + 1, backend)
    assert at_limit.state_adjusted_gross_income == limit
    assert RENTERS_ASSUMPTION in _ids(at_limit)
    assert RENTERS_ASSUMPTION not in _ids(above)


@pytest.mark.parametrize("year", YEARS)
def test_renters_credit_is_not_reported_without_tax_to_reduce(year):
    """A nonrefundable credit cannot help a return with no line 35 tax."""
    assert RENTERS_ASSUMPTION not in _ids(_renters(year, "Single", 10_000))


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", YEARS)
def test_ots_reports_the_same_california_readings(year):
    """OTS takes no CA facts and claims no renter's credit: the same records."""
    graph = _renters(year, "Married/Joint", 90_000)
    ots = _renters(year, "Married/Joint", 90_000, backend="ots")
    assert ots.assumptions == graph.assumptions
    assert _ids(ots) == {
        WAGES_ASSUMPTION,
        RENTERS_ASSUMPTION,
        "federal.form_8959.line_1.w2_box_1_used_as_box_5",
    }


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
    # Both columns negative: each moves to the other line as a positive amount
    # (Schedule CA instructions, line 27), so line 14 is 2,000, line 16 is
    # 1,000 and line 17 is 90,000 - 2,000 + 1,000.
    (2024, "Single", 90_000, -1_000, -2_000, {}, (2_000, 1_000, 89_000)),
]


def _ca_lines(year, status, inputs, facts, nodes):
    """Form 540 lines read from the graph runtime for this return."""
    tax_input = TaxReturnInput(year=year, state="CA", filing_status=status, **inputs)
    tax_input._state_facts = facts
    evaluator, _ = GraphBackend()._create_evaluator(tax_input)
    return tuple(evaluator.eval(node) for node in nodes)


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
    line_14, line_16, line_17 = lines
    facts = {"income_subtractions": column_b, "income_additions": column_c}
    assert _ca_lines(
        year,
        status,
        {**extra, "w2_income": wages},
        facts,
        ("ca_540_L14_ca_subtractions", "ca_540_L16_ca_additions"),
    ) == (line_14, line_16)
    result = _graph(
        year,
        status,
        **{**extra, "w2_income": wages},
        state_facts=state_facts.CA(
            income_subtractions=column_b, income_additions=column_c
        ),
    )
    assert result.state_adjusted_gross_income == line_17


# docs/validation/derivations/ca-2024-2025-schedule-ca-combined.md: Form 540
# line 17 when the line 27 totals mix tenforty's own entries with the rest.
COMBINED_CASES = [
    (
        2025,
        "Single",
        {
            "w2_income": 80_000,
            "schedule_1_income": 5_000,
            "taxable_interest": 1_500,
            "tax_exempt_interest": 1_000,
        },
        {"taxable_other_income": 0, "taxable_exempt_interest": 1_000},
        (6_500, 6_000),
        86_000,
    ),
    (
        2024,
        "Married/Joint",
        {
            "w2_income": 140_000,
            "schedule_1_income": 900,
            "taxable_interest": 2_000,
            "num_dependents": 2,
        },
        {"taxable_other_income": 0, "state_wages": 144_000},
        (2_900, 4_000),
        144_000,
    ),
]


@pytest.mark.parametrize(
    ("year", "status", "inputs", "facts", "line_27", "line_17"), COMBINED_CASES
)
def test_line_27_totals_less_own_entries_count_each_amount_once(
    year, status, inputs, facts, line_27, line_17
):
    """The rest of each column, beside tenforty's own entries, gives line 17.

    tenforty enters the exempt schedule_1_income, the other-state interest and
    the box 16 difference itself; income_subtractions and income_additions are
    the line 27 totals less those. Passing the full totals instead counts the
    overlap twice, which a single total cannot reveal, so it is documented
    (docs/states/CA.md), not refused.
    """
    column_b, column_c = line_27
    own_b = inputs["schedule_1_income"] - facts["taxable_other_income"]
    own_c = facts.get("taxable_exempt_interest", 0) + (
        facts.get("state_wages", inputs["w2_income"]) - inputs["w2_income"]
    )

    def line_17_with(subtractions, additions):
        return _graph(
            year,
            status,
            **inputs,
            state_facts=state_facts.CA(
                **facts, income_subtractions=subtractions, income_additions=additions
            ),
        ).state_adjusted_gross_income

    assert line_17_with(column_b - own_b, column_c - own_c) == line_17
    assert line_17_with(column_b, column_c) == line_17 - own_b + own_c


@pytest.mark.parametrize("year", YEARS)
def test_income_subtractions_settles_us_obligation_interest(year):
    """A supplied column B total, 0 included, ends the Treasury interest record."""
    absent = _graph(year, "Single", taxable_interest=500)
    supplied = _graph(
        year,
        "Single",
        taxable_interest=500,
        state_facts=state_facts.CA(income_subtractions=0),
    )
    assert US_INTEREST_ASSUMPTION in _ids(absent)
    assert US_INTEREST_ASSUMPTION not in _ids(supplied)
    record = next(r for r in absent.assumptions if r.id == US_INTEREST_ASSUMPTION)
    assert record.input_path == "state_facts.CA.income_subtractions"
    description = next(
        d.description
        for d in state_facts.available("CA", year)
        if d.name == "income_subtractions"
    )
    assert US_INTEREST_ASSUMPTION in description


def test_california_lottery_winnings_are_the_exempt_part_of_other_income():
    """Schedule CA line 8b: tenforty subtracts them once, not again as a fact.

    2025 Single, wages 80,000, California lottery winnings 3,000 (federal
    Schedule 1 line 8b). Line 17 80,000; line 19 80,000 - 5,706 = 74,294; Tax
    Table row 74,251-74,350, single, 3,349; less the $153 personal credit,
    3,196. Repeating the 3,000 in income_subtractions subtracts it twice.
    """
    right = _graph(
        2025,
        "Single",
        w2_income=80_000,
        schedule_1_income=3_000,
        state_facts=state_facts.CA(taxable_other_income=0),
    )
    twice = _graph(
        2025,
        "Single",
        w2_income=80_000,
        schedule_1_income=3_000,
        state_facts=state_facts.CA(taxable_other_income=0, income_subtractions=3_000),
    )
    assert (right.state_taxable_income, right.state_total_tax) == (74_294, 3_196)
    assert (
        twice.state_adjusted_gross_income == right.state_adjusted_gross_income - 3_000
    )
    assert NET_OF_ENTERED_ASSUMPTION in _ids(twice)


NET_OF_ENTERED_ASSUMPTION = "ca.schedule_ca.line_27.net_of_entered_amounts"


@pytest.mark.parametrize(
    ("inputs", "facts", "amount"),
    [
        (
            {"schedule_1_income": 1_000},
            {"taxable_other_income": 400, "income_subtractions": 0},
            "$600",
        ),
        ({}, {"state_wages": 89_000, "income_subtractions": 250}, "$1,000"),
        (
            {"tax_exempt_interest": 700},
            {"taxable_exempt_interest": 700, "income_additions": 0},
            "$700",
        ),
        ({}, {"state_wages": 92_500, "income_additions": -50}, "$2,500"),
    ],
    ids=[
        "column-b-other-income",
        "column-b-wages",
        "column-c-interest",
        "column-c-wages",
    ],
)
def test_a_total_beside_an_own_entry_is_reported_with_the_amount(inputs, facts, amount):
    """The column total is read as the rest of its column, and that is said."""
    for result in (
        _graph(
            2025, "Single", **inputs, state_facts=state_facts.CA(**facts)
        ).assumptions,
        _batch(2025, inputs, facts),
    ):
        records = [r for r in result if r.id == NET_OF_ENTERED_ASSUMPTION]
        assert len(records) == 1
        assert amount in records[0].text


def _batch(year, inputs, facts):
    frame = evaluate_returns(
        year=year,
        state="CA",
        filing_status="Single",
        backend="graph",
        state_facts=state_facts.CA(**facts),
        **{"w2_income": [90_000.0]} | {k: [float(v)] for k, v in inputs.items()},
    )
    return [
        Assumption.model_validate_json(record)
        for record in frame["assumptions"].to_list()[0]
    ]


@pytest.mark.parametrize(
    ("inputs", "facts"),
    [
        ({}, {"income_subtractions": 500, "income_additions": 500}),
        (
            {"schedule_1_income": 1_000},
            {"taxable_other_income": 1_000, "income_subtractions": 0},
        ),
        ({"tax_exempt_interest": 700}, {"taxable_exempt_interest": 700}),
        ({"schedule_1_income": 1_000}, {"taxable_other_income": 0}),
    ],
    ids=["no-own-entry", "other-income-all-taxed", "no-additions-fact", "no-fact"],
)
def test_no_overlap_record_without_both_a_total_and_an_own_entry(inputs, facts):
    """Absent when the fact has no own entry beside it, or no fact is given."""
    for result in (
        _graph(
            2025, "Single", **inputs, state_facts=state_facts.CA(**facts)
        ).assumptions,
        _batch(2025, inputs, facts),
    ):
        assert NET_OF_ENTERED_ASSUMPTION not in {r.id for r in result}

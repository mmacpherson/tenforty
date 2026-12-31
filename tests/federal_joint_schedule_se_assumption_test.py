"""The one-Schedule-SE assumption on Married/Joint returns with self-employment income.

Decision (Mike, 2026-12-24): until per-spouse inputs exist, a joint return
reports in ``result.assumptions`` that tenforty files one Schedule SE for the
household, with all self-employment income one spouse's and all wages the
other spouse's. The record carries no computed figure; these tests pin where it
appears and what it says. No expected tax value is asserted.

Every boundary below is transcribed from the IRS forms (retrieved 2026-12-24
from irs.gov), never from tenforty output:

- Schedule SE (Form 1040), Part I (2024:
  https://www.irs.gov/pub/irs-prior/f1040sse--2024.pdf; 2025:
  https://www.irs.gov/pub/irs-prior/f1040sse--2025.pdf), p. 1: line 4a
  multiplies the net profit by 92.35% (0.9235); line 4c stops with no
  self-employment tax below $400; line 7 is the social security wage base,
  $168,600 for 2024 and $176,100 for 2025 (the Social Security
  Administration's contribution and benefit base,
  https://www.ssa.gov/oact/cola/cbb.html); line 9 is line 7 less the
  wages on line 8a/8d.
- Schedule SE instructions, "Joint Returns" (2025:
  https://www.irs.gov/pub/irs-prior/i1040sse--2025.pdf, p. 2): if both
  spouses have self-employment income, each files a separate Schedule SE.

The record appears from net earnings of $400: 400 / 0.9235 = 433.1348...,
so a net profit of $433.14 (net earnings $400.004) records and $433.13
($399.996) does not.

The "both spouses" clause appears when net earnings exceed one wage base:
168,600 / 0.9235 = 182,566.3237... for 2024 and 176,100 / 0.9235 =
190,687.6015... for 2025.

The "self-employed spouse's wages" clause appears when wages plus net earnings
exceed the wage base. With a net profit of $100,000 (net earnings $92,350) the
wage boundary is 168,600 - 92,350 = $76,250 for 2024 and 176,100 - 92,350 =
$83,750 for 2025.
"""

import json
from fractions import Fraction

import pytest

from tenforty import UnsupportedInputError, evaluate_return, evaluate_returns
from tenforty import state_facts as facts
from tenforty.state_facts import JOINT_SCHEDULE_SE_ID
from tests.fixtures import ots_reference

WAGE_BASE = {2024: 168_600, 2025: 176_100}
NET_EARNINGS_RATE = Fraction(9235, 10_000)

RECORDS_AT = 433.14
NO_RECORD_AT = 433.13
BOTH_SPOUSES_ABOVE = {2024: 182_566.33, 2025: 190_687.61}
BOTH_SPOUSES_AT_OR_BELOW = {2024: 182_566.32, 2025: 190_687.60}
WAGE_CLAUSE_PROFIT = 100_000
WAGE_CLAUSE_WAGES_AT = {2024: 76_250, 2025: 83_750}

BOTH_SPOUSES_WORDS = "If both spouses had self-employment income"
SAME_SPOUSE_WAGES_WORDS = "If the self-employed spouse earned some of the wages"
OTHER_STATUSES = ["Single", "Head_of_House", "Married/Sep", "Widow(er)"]
GRAPH_YEARS = [2024, 2025]


def _ids(result) -> list[str]:
    return [record.id for record in result.assumptions]


def _record(result):
    (record,) = [r for r in result.assumptions if r.id == JOINT_SCHEDULE_SE_ID]
    return record


def _joint(year, **inputs):
    return evaluate_return(
        year=year,
        backend="graph",
        filing_status="Married/Joint",
        qbi_is_sstb=False,
        **inputs,
    )


def test_transcribed_boundaries_match_the_form_arithmetic():
    """The cent boundaries above straddle 400 and each line 7 base exactly."""
    assert Fraction(str(RECORDS_AT)) * NET_EARNINGS_RATE >= 400
    assert Fraction(str(NO_RECORD_AT)) * NET_EARNINGS_RATE < 400
    for year, base in WAGE_BASE.items():
        assert Fraction(str(BOTH_SPOUSES_ABOVE[year])) * NET_EARNINGS_RATE > base
        assert Fraction(str(BOTH_SPOUSES_AT_OR_BELOW[year])) * NET_EARNINGS_RATE <= base
        assert (
            WAGE_CLAUSE_WAGES_AT[year] + WAGE_CLAUSE_PROFIT * NET_EARNINGS_RATE == base
        )


@pytest.mark.parametrize("year", GRAPH_YEARS)
def test_wage_base_is_read_from_the_schedule_se_graph(year):
    """Schedule SE line 7, published for each year, is the graph's literal."""
    assert facts.social_security_wage_base(year) == WAGE_BASE[year]


def test_years_without_a_schedule_se_graph_have_no_wage_base():
    """OTS refuses self-employment income before 2024, so no base is needed."""
    assert facts.social_security_wage_base(2023) is None


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", GRAPH_YEARS)
def test_record_starts_at_400_of_net_earnings(year):
    """Line 4c: a share under $400 owes nothing, so a split can change the tax."""
    record = _record(_joint(year, self_employment_income=RECORDS_AT))
    assert record.state is None
    assert record.input_path is None
    assert record.value == "one_spouse"
    assert JOINT_SCHEDULE_SE_ID not in _ids(
        _joint(year, self_employment_income=NO_RECORD_AT)
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", GRAPH_YEARS)
def test_text_names_the_reading_and_the_missing_inputs(year):
    """Below both wage-base cases only the reading and the $400 and loss cases show."""
    text = _record(_joint(year, self_employment_income=RECORDS_AT)).text
    assert "one Schedule SE for the household" in text
    assert "all self_employment_income is treated as one spouse's" in text
    assert "all w2_income as the other spouse's wages" in text
    assert "Schedule SE line 8a is 0" in text
    assert "no per-spouse inputs" not in text
    assert (
        "To figure a Schedule SE for each spouse, pass filer_self_employment_income "
        "and spouse_self_employment_income, with filer_social_security_wages and "
        "spouse_social_security_wages when the return has wages." in text
    )
    assert (
        "can be overstated if one spouse's net earnings are positive but under $400"
        in text
    )
    assert "understated if one spouse's business had a loss" in text
    assert BOTH_SPOUSES_WORDS not in text
    assert SAME_SPOUSE_WAGES_WORDS not in text


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", GRAPH_YEARS)
def test_both_spouses_clause_starts_above_one_wage_base(year):
    """Two spouses each have a line 7 base, which matters only above one base."""
    above = _record(_joint(year, self_employment_income=BOTH_SPOUSES_ABOVE[year])).text
    assert BOTH_SPOUSES_WORDS in above
    assert "federal_total_tax can be understated" in above
    assert f"${WAGE_BASE[year]:,} wage base (line 7)" in above
    at = _record(
        _joint(year, self_employment_income=BOTH_SPOUSES_AT_OR_BELOW[year])
    ).text
    assert BOTH_SPOUSES_WORDS not in at


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", GRAPH_YEARS)
def test_same_spouse_wages_clause_starts_above_the_wage_base(year):
    """Wages fill lines 8a and 9 first, which matters only past the base."""
    above = _record(
        _joint(
            year,
            self_employment_income=WAGE_CLAUSE_PROFIT,
            w2_income=WAGE_CLAUSE_WAGES_AT[year] + 0.01,
        )
    ).text
    assert SAME_SPOUSE_WAGES_WORDS in above
    assert "federal_total_tax can be overstated" in above
    assert "lines 8a and 9" in above
    assert BOTH_SPOUSES_WORDS not in above
    at = _record(
        _joint(
            year,
            self_employment_income=WAGE_CLAUSE_PROFIT,
            w2_income=WAGE_CLAUSE_WAGES_AT[year],
        )
    ).text
    assert SAME_SPOUSE_WAGES_WORDS not in at


CENT_TRIPLES = {2024: (440, 168_193.66, 168_600), 2025: (440, 175_693.66, 176_100)}
"""(profit, wages, line 7 base) with wages + 92.35% of profit equal to the base.

440 x 0.9235 = 406.34 exactly, and 168,193.66 + 406.34 = 168,600 (2024),
175,693.66 + 406.34 = 176,100 (2025). Amounts are dollars and cents as
written; a binary float reading put the clause on the at-base return.
"""


def test_cent_triples_sum_to_the_base():
    """The triples are exact in cents, from the published 92.35% and line 7."""
    for profit, wages, base in CENT_TRIPLES.values():
        assert Fraction(str(wages)) + profit * NET_EARNINGS_RATE == base


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", GRAPH_YEARS)
@pytest.mark.parametrize(("cents", "clause"), [(-1, False), (0, False), (1, True)])
def test_same_spouse_wages_clause_is_exact_in_cents(year, cents, clause):
    """At the base exactly no clause; one cent over, the clause."""
    profit, wages, _ = CENT_TRIPLES[year]
    text = _record(
        _joint(
            year,
            self_employment_income=profit,
            w2_income=round(wages + cents / 100, 2),
        )
    ).text
    assert (SAME_SPOUSE_WAGES_WORDS in text) is clause


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", GRAPH_YEARS)
def test_both_clauses_together(year):
    """The brief's two cases, $300,000 of profit and $150,000 each, carry both."""
    text = _record(_joint(year, self_employment_income=300_000, w2_income=150_000)).text
    assert BOTH_SPOUSES_WORDS in text
    assert SAME_SPOUSE_WAGES_WORDS in text


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", GRAPH_YEARS)
@pytest.mark.parametrize("status", OTHER_STATUSES)
def test_other_filing_statuses_record_nothing(year, status):
    """One person files every other status's Schedule SE, with their own wages."""
    result = evaluate_return(
        year=year,
        backend="graph",
        filing_status=status,
        self_employment_income=300_000,
        qbi_is_sstb=False,
        w2_income=150_000,
    )
    assert JOINT_SCHEDULE_SE_ID not in _ids(result)


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", GRAPH_YEARS)
@pytest.mark.parametrize("profit", [0, -50_000])
def test_no_net_profit_records_nothing(year, profit):
    """Without a net profit tenforty figures no Schedule SE to split."""
    result = _joint(year, self_employment_income=profit, w2_income=150_000)
    assert JOINT_SCHEDULE_SE_ID not in _ids(result)


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", GRAPH_YEARS)
def test_state_returns_carry_the_federal_record(year):
    """The record is federal, so a state return carries it with state null."""
    result = _joint(year, state="CA", self_employment_income=50_000, w2_income=50_000)
    assert _record(result).state is None


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", GRAPH_YEARS)
def test_record_is_the_only_change(year, monkeypatch):
    """Recording is reporting only: suppressing it changes no other field."""
    inputs = {"self_employment_income": 150_000, "w2_income": 150_000}
    with_record = _joint(year, **inputs)
    monkeypatch.setattr(facts, "joint_schedule_se_assumption", lambda *_: None)
    without_record = _joint(year, **inputs)
    assert with_record.model_dump(exclude={"assumptions"}) == (
        without_record.model_dump(exclude={"assumptions"})
    )
    assert sorted(set(_ids(with_record)) - set(_ids(without_record))) == [
        JOINT_SCHEDULE_SE_ID
    ]
    assert set(_ids(without_record)) <= set(_ids(with_record))


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", GRAPH_YEARS)
def test_ots_2024_and_2025_apply_the_same_reading(year):
    """OTS files one Schedule SE with line 8a 0 on a joint return, like the graph."""
    above = ots_reference.evaluate_return(
        year=year,
        backend="ots",
        filing_status="Married/Joint",
        self_employment_income=BOTH_SPOUSES_ABOVE[year],
    )
    assert BOTH_SPOUSES_WORDS in _record(above).text
    below = ots_reference.evaluate_return(
        year=year,
        backend="ots",
        filing_status="Married/Joint",
        self_employment_income=NO_RECORD_AT,
    )
    assert JOINT_SCHEDULE_SE_ID not in _ids(below)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", range(2018, 2024))
def test_ots_before_2024_refuses_self_employment_income(year):
    """No return before 2024 computes Schedule SE, so none carries the record."""
    with pytest.raises(UnsupportedInputError, match="self_employment_income"):
        evaluate_return(
            year=year,
            backend="ots",
            filing_status="Married/Joint",
            self_employment_income=10_000,
        )


@pytest.mark.requires_graph
@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
def test_batch_rows_agree_with_scalar(on_error):
    """Each batch row carries the record exactly where the scalar does."""
    rows = {
        "year": [2024, 2024, 2025, 2025, 2025],
        "filing_status": [
            "Married/Joint",
            "Married/Joint",
            "Married/Joint",
            "Single",
            "Married/Joint",
        ],
        "qbi_is_sstb": [False] * 5,
        "self_employment_income": [RECORDS_AT, NO_RECORD_AT, 300_000.0, 300_000.0, 0.0],
        "w2_income": [0.0, 0.0, 150_000.0, 150_000.0, 150_000.0],
    }
    frame = evaluate_returns(backend="graph", mode="zip", on_error=on_error, **rows)
    expected = [True, False, True, False, False]
    assert frame.height == len(expected)
    for row, recorded in zip(frame.iter_rows(named=True), expected, strict=True):
        scalar = evaluate_return(
            backend="graph",
            on_error=on_error,
            **{name: row[name] for name in rows},
        )
        encoded = [json.loads(item)["id"] for item in row["assumptions"]]
        assert encoded == _ids(scalar)
        assert (JOINT_SCHEDULE_SE_ID in encoded) is recorded


@pytest.mark.without_ots
@pytest.mark.parametrize(
    ("year", "engine", "remedy"),
    [
        (
            2025,
            "graph",
            (
                "To figure a Schedule SE for each spouse, pass "
                "filer_self_employment_income"
            ),
        ),
        (
            2024,
            "ots",
            (
                "OTS figures one Schedule SE. To figure one for each spouse, use "
                "backend='graph' and pass filer_self_employment_income"
            ),
        ),
        (
            2026,
            "graph",
            (
                "tenforty has no per-spouse inputs for this year: the graph backend "
                "takes filer_self_employment_income"
            ),
        ),
    ],
)
def test_text_names_the_per_spouse_route(year, engine, remedy, monkeypatch):
    """The record names the inputs that remove it, and the backend that takes them.

    No released graph or OTS year outside 2024-2025 records it today (no
    wage base is read for 2026), so a stand-in base is supplied for it.
    """
    monkeypatch.setattr(
        facts, "social_security_wage_base", lambda y: WAGE_BASE.get(y, 1_000_000)
    )
    row = facts.FactRow(year=year, state=None, status="Married/Joint", engine=engine)
    record = facts.joint_schedule_se_assumption(
        row, {"self_employment_income": 50_000.0, "w2_income": 0.0}
    )
    assert record is not None
    assert remedy in record.text
    assert record.text.endswith(
        "spouse_social_security_wages when the return has wages."
        if year != 2026
        else "spouse_social_security_wages when the return has wages, for 2024-2025."
    )

"""A Schedule SE for each spouse on a 2024 or 2025 joint return.

The fixture rows are independent derivations from IRS final-edition forms and
instructions; see tests/fixtures/joint-per-spouse-se/evidence.md.
"""

import csv
import math
from decimal import Decimal, Inexact, Rounded, localcontext
from pathlib import Path

import pytest
from hypothesis import assume, given
from hypothesis import strategies as st

from tenforty import evaluate_return, evaluate_returns, marginal_rate, solve_for_income
from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput, UnsupportedInputError
from tenforty.state_facts import JOINT_SCHEDULE_SE_ID, QBI_LOSS_CARRYFORWARD_ID
from tests.fixtures import ots_reference

pytestmark = pytest.mark.requires_graph

FIXTURE = Path(__file__).parent / "fixtures" / "joint-per-spouse-se" / "cases.csv"
ROWS = list(csv.DictReader(FIXTURE.open(newline="")))

# The forms carry exact figures (no intermediate rounding; README "Rounding"),
# and the graph evaluates exactly, so the only difference is the binary64
# result: under 1e-9 dollars at these magnitudes. Tax Table lines are whole
# dollars and are held to the same bound.
TOLERANCE = 1e-8

SE_LINES = {
    "L2": "L2_business_profit",
    "L3": "L3_net_se_earnings",
    "L4a": "L4a_adjusted_se_earnings",
    "L4b": "L4b_optional_method",
    "L4c": "L4c_total_se_earnings",
    "L6": "L4c_taxable",
    "L7": "L6_ss_wage_base",
    "L8a": "L5_w2_ss_wages",
    "L8d": "L5_w2_ss_wages",
    "L9": "L7_remaining_wage_base",
    "L10": "L8b_ss_tax",
    "L11": "L9_medicare_tax",
    "L12": "L10_se_tax",
    "L13": "L11_se_tax_deduction",
}
SCHEDULE_SE = {"filer": "us_schedule_se_", "spouse": "us_schedule_se_b_"}

RETURN_LINES = {
    "f1040_L1a": "us_1040_L1a_wages",
    "s1_L3": "us_schedule_1_L3_business_income",
    "s1_L10": "us_schedule_1_L10_additional_income",
    "s1_L15": "us_schedule_1_L15_self_employment_tax_deduction",
    "s1_L26": "us_schedule_1_L26_total_adjustments",
    "f1040_L9": "us_1040_L9_total_income",
    "f1040_L10": "us_schedule_1_L26_total_adjustments",
    "agi": "us_1040_L11_agi",
    "std_deduction": "us_1040_L12Final_deduction_amount",
    "f8995_L11_ti_before_qbi": "us_form_8995_L12_taxable_income_before",
    "f8995_L2": "us_form_8995_L5_total_qbi",
    # Line 4 is line 2 plus a zero prior-year loss (line 3), floored at zero:
    # the graph's applicable QBI, at 100% for a business that is not an SSTB.
    "f8995_L4": "us_form_8995_A_QBI",
    "f8995_L5": "us_form_8995_L6_qbi_component",
    "f8995_L10": "us_form_8995_L11_combined_qbi_component",
    "f8995_L13": "us_form_8995_L14_taxable_income_less_cg",
    "f8995_L14": "us_form_8995_L15_income_limitation",
    "f8995_L15": "us_form_8995_L16_qbi_deduction",
    "f8959_L1": "us_form_8959_L1_medicare_wages",
    "f8959_L4": "us_form_8959_L4_total_medicare_wages",
    "f8959_L5": "us_form_8959_L5_threshold",
    "f8959_L6": "us_form_8959_L6_excess_wages",
    "f8959_L7": "us_form_8959_L7_additional_medicare_wages",
    "f8959_L8": "us_form_8959_L8_se_income",
    "f8959_L9": "us_form_8959_L9_threshold_se",
    "f8959_L11": "us_form_8959_L11_remaining_threshold",
    "f8959_L12": "us_form_8959_L12_se_subject_to_tax",
    "f8959_L13": "us_form_8959_L13_additional_medicare_se",
    "f8959_L18": "us_form_8959_L18_total_additional_medicare",
    "sch2_L4": "us_schedule_2_L4_self_employment_tax",
    # The graph numbers Schedule 2's Additional Medicare Tax line L8; there is
    # no net investment income in any row.
    "sch2_L11": "us_schedule_2_L8_additional_medicare_niit",
    "sch2_L21": "us_schedule_2_L21_total_other_taxes",
    "f1040_L13_qbi": "us_form_8995_L16_qbi_deduction",
    "f1040_L14": "us_1040_L14_total_deductions",
    "taxable_income": "us_1040_L15_taxable_income",
    "f1040_L16_tax": "us_1040_L16_tax",
    "f6251_L4_amti": "us_form_6251_L4_amti",
    "f6251_L9_tmt": "us_form_6251_L9_tentative_min_tax",
    "sch2_L2_amt": "us_form_6251_L11_amt",
    "f1040_L17": "us_schedule_2_L3_part1_total",
    "f1040_L18": "us_1040_L18_total_tax_before_credits",
    "f1040_L22": "us_1040_L22_tax_after_credits",
    "f1040_L23": "us_schedule_2_L21_total_other_taxes",
    "total_tax_L24": "us_1040_L24_total_tax",
}

# Lines the graph has no node for. The per-business QBI (column c of line 1),
# the prior-year loss (line 3) and the carryforward (line 16) are Form 8995
# lines the graph folds into line 2; Schedule SE lines 5a, 5b, 8b and 8c are
# church and tips lines no row uses; Form 8959 line 10 is line 4 again; the
# net capital gain (Form 8995 line 12) is zero in every row.
NOT_EXPOSED = {
    "f8995_L1i_qbi",
    "f8995_L1ii_qbi",
    "f8995_L3",
    "f8995_L12",
    "f8995_L16",
    "f8959_L10",
    *(f"{owner}_sse_{line}" for owner in SCHEDULE_SE for line in ("L5a", "L5b")),
    *(f"{owner}_sse_{line}" for owner in SCHEDULE_SE for line in ("L8b", "L8c")),
}

# Form 8959 reads W-2 box 5; tenforty reads household box 1 there (the
# federal.form_8959.line_1.w2_box_1_used_as_box_5 record). A row whose box 5
# differs from box 1 is not comparable on lines that depend on it.
MEDICARE_WAGE_LINES = {
    "f8959_L1",
    "f8959_L4",
    "f8959_L6",
    "f8959_L7",
    "f8959_L11",
    "f8959_L12",
    "f8959_L13",
    "f8959_L18",
    "sch2_L11",
    "sch2_L21",
    "f1040_L23",
    "total_tax_L24",
}

TWO_BUSINESSES = "federal.form_8995a.two_businesses"
PA_JOINT_CLASSES = "pa.pa_40.joint_class_household_totals"


def _amount(text: str) -> float:
    return float(Decimal(text))


def _inputs(row: dict) -> dict:
    return {
        "year": int(row["tax_year"]),
        "filing_status": "Married/Joint",
        "eitc_eligible": False,
        "w2_income": _amount(row["filer_w2_wages"]) + _amount(row["spouse_w2_wages"]),
        "qbi_is_sstb": False,
        "filer_self_employment_income": _amount(row["filer_se_net_profit"]),
        "spouse_self_employment_income": _amount(row["spouse_se_net_profit"]),
        "filer_social_security_wages": _amount(row["filer_ss_wages_box3"]),
        "spouse_social_security_wages": _amount(row["spouse_ss_wages_box3"]),
    }


def _box_5_is_box_1(row: dict) -> bool:
    return all(
        Decimal(row[f"{owner}_medicare_wages_box5"])
        == Decimal(row[f"{owner}_w2_wages"])
        for owner in SCHEDULE_SE
    )


def _two_business_refusal(row: dict) -> bool:
    return row["form_8995a_required"] == "yes" and all(
        Decimal(row[f"{owner}_se_net_profit"]) != 0 for owner in SCHEDULE_SE
    )


def _expected_lines(row: dict) -> dict[str, str]:
    lines = {}
    for owner, prefix in SCHEDULE_SE.items():
        for line, node in SE_LINES.items():
            column = f"{owner}_sse_{line}"
            if row[column] != "":
                lines[column] = prefix + node
    for column, node in RETURN_LINES.items():
        if row[column] != "":
            lines[column] = node
    if not _box_5_is_box_1(row):
        lines = {c: n for c, n in lines.items() if c not in MEDICARE_WAGE_LINES}
    return lines


def _evaluator(row: dict):
    evaluator, _ = GraphBackend()._create_evaluator(TaxReturnInput(**_inputs(row)))
    return evaluator


def test_fixture_is_the_derivation_as_delivered():
    """76 rows, 38 per year, with every printed line accounted for."""
    assert len(ROWS) == 76
    assert {int(r["tax_year"]) for r in ROWS} == {2024, 2025}
    columns = {column for column in ROWS[0] if not column.endswith("_who")}
    printed = {
        column
        for column in columns
        if "_sse_L" in column
        or column.startswith(("f8995_L", "f8959_L", "sch2_L", "s1_L", "f1040_L"))
    }
    mapped = {
        f"{owner}_sse_{line}" for owner in SCHEDULE_SE for line in SE_LINES
    } | set(RETURN_LINES)
    assert printed - mapped == NOT_EXPOSED


@pytest.mark.parametrize("row", ROWS, ids=[r["case_id"] for r in ROWS])
def test_every_exposed_line_matches_the_derivation(row):
    """Each spouse's Schedule SE and every return line agree with the forms."""
    evaluator = _evaluator(row)
    mismatches = {
        column: (row[column], evaluator.eval(node))
        for column, node in _expected_lines(row).items()
        if not math.isclose(
            evaluator.eval(node),
            _amount(row[column]),
            rel_tol=0,
            abs_tol=TOLERANCE,
        )
    }
    assert not mismatches, mismatches
    for owner, prefix in SCHEDULE_SE.items():
        if row[f"{owner}_sse_files"] == "no":
            assert evaluator.eval(prefix + "L10_se_tax") == 0
            assert evaluator.eval(prefix + "L11_se_tax_deduction") == 0


@pytest.mark.parametrize("row", ROWS, ids=[r["case_id"] for r in ROWS])
def test_public_result_and_records(row):
    """The public result carries the same totals, and records what it does not do."""
    if _two_business_refusal(row):
        with pytest.raises(UnsupportedInputError) as refused:
            evaluate_return(**_inputs(row))
        assert refused.value.identifier == TWO_BUSINESSES
        assert refused.value.code == "unsupported_input"
        return
    result = evaluate_return(**_inputs(row))
    assert math.isclose(
        result.federal_se_tax, _amount(row["sch2_L4"]), rel_tol=0, abs_tol=TOLERANCE
    )
    assert math.isclose(
        result.federal_adjusted_gross_income,
        _amount(row["agi"]),
        rel_tol=0,
        abs_tol=TOLERANCE,
    )
    if row["total_tax_L24"] and _box_5_is_box_1(row):
        assert math.isclose(
            result.federal_total_tax,
            _amount(row["total_tax_L24"]),
            rel_tol=0,
            abs_tol=TOLERANCE,
        )
    ids = {record.id for record in result.assumptions}
    assert JOINT_SCHEDULE_SE_ID not in ids
    loss = row["f8995_L16"] != "" and Decimal(row["f8995_L16"]) < 0
    assert (QBI_LOSS_CARRYFORWARD_ID in ids) == loss


def test_batch_matches_single_returns_and_refuses_rows():
    """evaluate_returns gives each row's result, and refuses a two-business row."""
    rows = [r for r in ROWS if r["tax_year"] == "2025" and not _two_business_refusal(r)]
    columns = {
        name: [_inputs(r)[name] for r in rows]
        for name in _inputs(rows[0])
        if name not in ("year", "filing_status")
    }
    frame = evaluate_returns(
        year=2025, filing_status="Married/Joint", mode="zip", **columns
    )
    for index, row in enumerate(rows):
        single = evaluate_return(**_inputs(row))
        assert frame["federal_total_tax"][index] == single.federal_total_tax
        assert frame["federal_se_tax"][index] == single.federal_se_tax
    refused = next(r for r in ROWS if r["case_id"] == "2025-h-both250k")
    with pytest.raises(UnsupportedInputError) as error:
        evaluate_returns(
            year=2025,
            filing_status="Married/Joint",
            mode="zip",
            **{
                name: [_inputs(rows[0])[name], _inputs(refused)[name]]
                for name in columns
            },
        )
    assert error.value.identifier == TWO_BUSINESSES
    assert error.value.details["row_index"] == 1


@pytest.mark.parametrize(
    "case_id", ["2024-a1", "2024-a2", "2024-d1", "2025-a1", "2025-a2", "2025-f4"]
)
def test_one_owner_with_no_covered_wages_is_the_legacy_return(case_id):
    """With one owner and no covered wages of theirs, the aggregate input agrees."""
    row = next(r for r in ROWS if r["case_id"] == case_id)
    inputs = _inputs(row)
    if inputs["spouse_self_employment_income"] or inputs["filer_social_security_wages"]:
        pytest.fail(f"{case_id} is not a one-owner row with no owner wages")
    split = evaluate_return(**inputs)
    legacy = evaluate_return(
        year=inputs["year"],
        filing_status="Married/Joint",
        eitc_eligible=False,
        w2_income=inputs["w2_income"],
        self_employment_income=inputs["filer_self_employment_income"],
    )
    for field in type(split).model_fields:
        if field != "assumptions":
            assert getattr(split, field) == getattr(legacy, field), field
    assert JOINT_SCHEDULE_SE_ID in {a.id for a in legacy.assumptions}
    assert math.isclose(
        legacy.federal_total_tax,
        _amount(row["total_tax_L24"]),
        rel_tol=0,
        abs_tol=TOLERANCE,
    )


def test_conductor_references_2025():
    """The three published audit references for 2025."""
    base = dict(year=2025, filing_status="Married/Joint", eitc_eligible=False)
    a2 = evaluate_return(
        **base,
        w2_income=150_000,
        filer_self_employment_income=150_000,
        spouse_self_employment_income=0,
        filer_social_security_wages=0,
        spouse_social_security_wages=150_000,
    )
    b1 = evaluate_return(
        **base,
        w2_income=150_000,
        filer_self_employment_income=150_000,
        spouse_self_employment_income=0,
        filer_social_security_wages=150_000,
        spouse_social_security_wages=0,
    )
    c1 = evaluate_return(
        **base,
        filer_self_employment_income=150_000,
        spouse_self_employment_income=150_000,
    )
    assert round(a2.federal_total_tax, 2) == 62_440.39
    assert round(b1.federal_total_tax, 2) == 49_838.00
    assert round(c1.federal_total_tax, 2) == 75_985.90


# Validation -----------------------------------------------------------------

SPLIT = dict(
    year=2025,
    filing_status="Married/Joint",
    w2_income=100_000.0,
    filer_self_employment_income=50_000.0,
    spouse_self_employment_income=0.0,
    filer_social_security_wages=0.0,
    spouse_social_security_wages=100_000.0,
)


@pytest.mark.parametrize("missing", ["filer", "spouse"])
def test_pair_is_both_or_neither(missing):
    """One of the pair alone is refused, naming the missing one."""
    inputs = dict(SPLIT)
    del inputs[f"{missing}_self_employment_income"]
    with pytest.raises(
        ValueError, match=f"{missing}_self_employment_income is missing"
    ):
        evaluate_return(**inputs)


def test_zero_aggregate_is_accepted_and_nonzero_refused():
    """The aggregate cannot also be passed with a value."""
    evaluate_return(**SPLIT, self_employment_income=0.0)
    with pytest.raises(ValueError, match="not both"):
        evaluate_return(**SPLIT, self_employment_income=50_000.0)
    with pytest.raises(ValueError, match="not both"):
        evaluate_returns(**{**SPLIT, "self_employment_income": [50_000.0]})


@pytest.mark.parametrize(
    "status", ["Single", "Married/Sep", "Head_of_House", "Widow(er)"]
)
def test_split_is_joint_only(status):
    """Other statuses have one Schedule SE."""
    with pytest.raises(ValueError, match="apply only to Married/Joint"):
        evaluate_return(**{**SPLIT, "filing_status": status})


def test_covered_wages_need_the_pair():
    """Owner wages without the split are refused."""
    with pytest.raises(ValueError, match="applies only with"):
        evaluate_return(
            year=2025,
            filing_status="Married/Joint",
            self_employment_income=50_000.0,
            filer_social_security_wages=0.0,
        )


@pytest.mark.parametrize(
    "missing", ["filer_social_security_wages", "spouse_social_security_wages"]
)
def test_incomplete_split_with_wages_is_refused(missing):
    """With wages on the return, both spouses' covered wages are required."""
    inputs = dict(SPLIT)
    del inputs[missing]
    with pytest.raises(UnsupportedInputError) as refused:
        evaluate_return(**inputs)
    assert refused.value.code == "required_fact"
    assert refused.value.identifier == missing
    with pytest.raises(UnsupportedInputError):
        evaluate_returns(
            year=2025,
            filing_status="Married/Joint",
            **{
                name: [value]
                for name, value in inputs.items()
                if name not in ("year", "filing_status")
            },
        )


def test_no_wages_reads_omitted_covered_wages_as_zero():
    """Without wages, omitted covered wages are zero."""
    inputs = dict(SPLIT, w2_income=0.0)
    del inputs["filer_social_security_wages"]
    del inputs["spouse_social_security_wages"]
    assert evaluate_return(**inputs) == evaluate_return(
        **inputs, filer_social_security_wages=0.0, spouse_social_security_wages=0.0
    )


@pytest.mark.requires_ots
@pytest.mark.filterwarnings("ignore::tenforty.models.OTSBackendDeprecationWarning")
@pytest.mark.parametrize("year", [2018, 2023, 2024, 2025])
def test_ots_refuses_the_split(year):
    """OTS figures one Schedule SE."""
    with pytest.raises(UnsupportedInputError) as refused:
        ots_reference.evaluate_return(**{**SPLIT, "year": year}, backend="ots")
    assert refused.value.details["engine"] == "ots"
    assert str(year) in str(refused.value)


def test_split_solves_and_rates_each_spouse():
    """A solve or a rate varies one spouse's business, not the total."""
    target = evaluate_return(**SPLIT).federal_total_tax
    inputs = dict(SPLIT, filer_self_employment_income=0.0)
    solved = solve_for_income(
        target, **inputs, for_input="filer_self_employment_income"
    )
    assert solved == pytest.approx(50_000.0, abs=0.05)
    wages = solve_for_income(
        target, **dict(SPLIT, w2_income=0.0), for_input="w2_income"
    )
    assert wages == pytest.approx(100_000.0, abs=0.05)
    covered = solve_for_income(
        evaluate_return(
            **dict(SPLIT, filer_social_security_wages=150_000.0)
        ).federal_total_tax,
        **SPLIT,
        for_input="filer_social_security_wages",
    )
    assert evaluate_return(
        **dict(SPLIT, filer_social_security_wages=covered)
    ).federal_total_tax == pytest.approx(
        evaluate_return(
            **dict(SPLIT, filer_social_security_wages=150_000.0)
        ).federal_total_tax,
        abs=0.01,
    )
    with pytest.raises(UnsupportedInputError) as refused:
        marginal_rate(**SPLIT, wrt="self_employment_income")
    assert refused.value.code == "invalid_axis"
    with pytest.raises(UnsupportedInputError):
        marginal_rate(
            year=2025,
            filing_status="Married/Joint",
            self_employment_income=10.0,
            wrt="spouse_self_employment_income",
        )


# The household total and the decimal context --------------------------------

SKEWED = dict(
    year=2025,
    filing_status="Married/Joint",
    w2_income=60_000.0,
    filer_self_employment_income=98_765.43,
    spouse_self_employment_income=43_210.87,
    filer_social_security_wages=30_000.0,
    spouse_social_security_wages=30_000.0,
)


def test_household_total_ignores_the_callers_decimal_context():
    """A four-digit context that traps inexact results changes nothing."""
    single = evaluate_return(**SKEWED)
    columns = {k: [v] for k, v in SKEWED.items() if k not in ("year", "filing_status")}
    batch = evaluate_returns(year=2025, filing_status="Married/Joint", **columns)
    solve_inputs = dict(SKEWED, filer_self_employment_income=0.0)
    solved = solve_for_income(
        single.federal_total_tax,
        **solve_inputs,
        for_input="filer_self_employment_income",
    )
    with localcontext() as context:
        context.prec = 4
        context.traps[Inexact] = True
        context.traps[Rounded] = True
        assert TaxReturnInput(**SKEWED).self_employment_income == 141_976.3
        assert evaluate_return(**SKEWED) == single
        assert evaluate_returns(
            year=2025, filing_status="Married/Joint", **columns
        ).equals(batch)
        assert (
            solve_for_income(
                single.federal_total_tax,
                **solve_inputs,
                for_input="filer_self_employment_income",
            )
            == solved
        )


def test_an_unrepresentable_household_total_is_refused():
    """Two finite profits whose sum overflows a float are refused, not inf."""
    with pytest.raises(ValueError, match="too large to represent"):
        TaxReturnInput(
            year=2025,
            filing_status="Married/Joint",
            filer_self_employment_income=1.7e308,
            spouse_self_employment_income=1.7e308,
        )


# States reading each spouse's Schedule SE ------------------------------------


def _state_line(state: str, node: str, filer: float, spouse: float, **extra):
    year = extra.pop("year", 2025)
    evaluator, _ = GraphBackend()._create_evaluator(
        TaxReturnInput(
            year=year,
            filing_status="Married/Joint",
            state=state,
            filer_self_employment_income=filer,
            spouse_self_employment_income=spouse,
            **extra,
        )
    )
    return evaluator.eval(node)


PA_TAXABLE = "pa_40_L9_total_pa_taxable_income"


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("filer", "spouse", "same_as"),
    [
        # Cancelling: the spouse's loss does not erase the filer's income.
        (100_000.0, -100_000.0, (100_000.0, 0.0)),
        # Unequal.
        (100_000.0, -50_000.0, (100_000.0, 0.0)),
        # Mirrored: the loss is the filer's.
        (-100_000.0, 100_000.0, (0.0, 100_000.0)),
        (-50_000.0, 100_000.0, (100_000.0, 0.0)),
        # Both businesses lost: no business income for either spouse.
        (-100_000.0, -50_000.0, (0.0, 0.0)),
    ],
)
def test_pa_line_4_never_nets_one_spouses_loss_against_the_other(
    year, filer, spouse, same_as
):
    """PA DFO-02 p.15: one spouse's loss may not offset the other's income."""
    assert _state_line("PA", PA_TAXABLE, filer, spouse, year=year) == _state_line(
        "PA", PA_TAXABLE, *same_as, year=year
    )


@pytest.mark.parametrize("year", [2024, 2025])
def test_pa_one_owner_split_is_the_legacy_return(year):
    """With one owner, the split's PA return is the household one."""
    for profit in (60_000.0, -60_000.0, 0.4):
        split = evaluate_return(
            year=year,
            filing_status="Married/Joint",
            state="PA",
            filer_self_employment_income=profit,
            spouse_self_employment_income=0.0,
        )
        legacy = evaluate_return(
            year=year,
            filing_status="Married/Joint",
            state="PA",
            self_employment_income=profit,
        )
        assert split.state_taxable_income == legacy.state_taxable_income
        assert split.state_total_tax == legacy.state_total_tax


def test_pa_household_record_leaves_out_a_split_business():
    """Only the gain and rental classes can still bring the household record."""
    business_only = evaluate_return(
        year=2025,
        filing_status="Married/Joint",
        state="PA",
        filer_self_employment_income=100_000.0,
        spouse_self_employment_income=-100_000.0,
    )
    assert PA_JOINT_CLASSES not in {r.id for r in business_only.assumptions}
    with_rent = evaluate_return(
        year=2025,
        filing_status="Married/Joint",
        state="PA",
        filer_self_employment_income=100_000.0,
        spouse_self_employment_income=-100_000.0,
        rental_income=5_000.0,
    )
    (record,) = [r for r in with_rent.assumptions if r.id == PA_JOINT_CLASSES]
    assert record.text.startswith("Pennsylvania PA-40 lines 5 ")
    assert "Line 4 (business income) is figured for each spouse" in record.text
    legacy = evaluate_return(
        year=2025,
        filing_status="Married/Joint",
        state="PA",
        self_employment_income=-50_000.0,
    )
    (record,) = [r for r in legacy.assumptions if r.id == PA_JOINT_CLASSES]
    assert record.text.startswith("Pennsylvania PA-40 lines 4 ")


PA_LINE_4 = "pa_40_L4Net_business_income_line"


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("filer", "spouse", "line_4"),
    [
        # Each spouse's schedule is rounded to whole dollars before the two
        # are added: 100 + 100, where the household's 200.80 would give 201.
        (100.40, 100.40, 200.0),
        # Only the income: the spouse's loss stays on their own schedule.
        (100_000.0, -50_000.0, 100_000.0),
        (-50_000.0, 100_000.0, 100_000.0),
    ],
)
def test_pa_line_4_adds_each_spouses_rounded_income(year, filer, spouse, line_4):
    """Structural: each owner is rounded, and only income is added.

    Values: tests/joint_per_spouse_se_states_test.py (independent fixture).
    """
    assert _state_line("PA", PA_LINE_4, filer, spouse, year=year) == line_4


@pytest.mark.parametrize("year", [2024, 2025])
def test_pa_both_losses_add_nothing_to_taxable_income(year):
    """With both businesses lost, line 4 shows a loss and taxes nothing."""
    assert _state_line("PA", PA_LINE_4, -100_000.0, -50_000.0, year=year) < 0
    assert _state_line("PA", PA_TAXABLE, -100_000.0, -50_000.0, year=year) == 0


MA_LINE_11 = "ma_1_L11_contribution_deduction"
MA_ONE_EARNER = "ma.form_1.line_11.one_earner"
MA_MEDICARE = "ma.form_1.line_11.covered_wages_as_medicare_wages"


def _ma_split(year, filer, spouse, filer_wages, spouse_wages, **extra) -> dict:
    return dict(
        year=year,
        filing_status="Married/Joint",
        state="MA",
        w2_income=filer_wages + spouse_wages,
        filer_self_employment_income=filer,
        spouse_self_employment_income=spouse,
        filer_social_security_wages=filer_wages,
        spouse_social_security_wages=spouse_wages,
        **extra,
    )


def _ma_line_11(year, filer, spouse, filer_wages, spouse_wages):
    inputs = _ma_split(year, filer, spouse, filer_wages, spouse_wages)
    evaluator, _ = GraphBackend()._create_evaluator(TaxReturnInput(**inputs))
    return evaluator.eval(MA_LINE_11)


@pytest.mark.parametrize("year", [2024, 2025])
def test_ma_caps_each_spouses_self_employment_tax_separately(year):
    """Form 1 lines 11a and 11b: $2,000 each, so two earners can deduct twice one."""
    both = _state_line("MA", MA_LINE_11, 50_000.0, 50_000.0, year=year)
    filer = _state_line("MA", MA_LINE_11, 50_000.0, 0.0, year=year)
    spouse = _state_line("MA", MA_LINE_11, 0.0, 50_000.0, year=year)
    assert filer == spouse
    assert both == filer + spouse
    assert both > filer


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("filer", "spouse", "filer_wages", "spouse_wages"),
    [(0.0, 50_000.0, 40_000.0, 0.0), (50_000.0, 0.0, 0.0, 40_000.0)],
)
def test_ma_each_spouse_caps_their_own_wages_and_self_employment_tax(
    year, filer, spouse, filer_wages, spouse_wages
):
    """Independent derivation (Form 1 instructions, line 11; c.62 s.3.B(a)(4)).

    One spouse's covered wages of $40,000 paid 7.65%, $3,060; the other's
    $50,000 profit paid 15.3% of 92.35% of it, $7,064.78. Each line is
    capped at $2,000, so line 11 is $4,000 whichever spouse earns which.
    """
    assert _ma_line_11(year, filer, spouse, filer_wages, spouse_wages) == 4_000.0


@pytest.mark.parametrize("year", [2024, 2025])
def test_ma_line_11_rounds_each_spouses_line(year):
    """Independent derivation: lines 11a and 11b in whole dollars, then added.

    Filer: 7.65% of $10,000 covered wages, $765. Spouse: 15.3% of 92.35% of
    $5,000, $706.4775, entered as $706. Line 11 is $1,471.
    """
    assert _ma_line_11(year, 0.0, 5_000.0, 10_000.0, 0.0) == 1_471.0


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("profit", [60_000.0, 3_000.0, -5_000.0])
def test_ma_split_with_everything_on_the_filer_is_the_legacy_line_11(year, profit):
    """With the filer earning all of it, the one-line reading is exact."""
    legacy, _ = GraphBackend()._create_evaluator(
        TaxReturnInput(
            year=year,
            filing_status="Married/Joint",
            state="MA",
            w2_income=30_000.0,
            self_employment_income=profit,
        )
    )
    split = _ma_line_11(year, profit, 0.0, 30_000.0, 0.0)
    assert split == legacy.eval(MA_LINE_11)


@pytest.mark.parametrize("year", [2024, 2025])
def test_ma_one_earner_record_is_for_the_legacy_path(year):
    """The one-line convention is reported only where ownership is unknown."""
    legacy = evaluate_return(
        year=year,
        filing_status="Married/Joint",
        state="MA",
        w2_income=40_000.0,
        self_employment_income=50_000.0,
    )
    (record,) = [r for r in legacy.assumptions if r.id == MA_ONE_EARNER]
    assert record.value == "all_wages_to_filer"
    assert "figured on one line" in record.text
    assert "never low" not in record.text
    split = evaluate_return(**_ma_split(year, 0.0, 50_000.0, 40_000.0, 0.0))
    assert MA_ONE_EARNER not in {r.id for r in split.assumptions}


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("filer_wages", "spouse_wages", "reported"),
    [
        # Each line already at the $2,000 cap: more Medicare changes nothing.
        (40_000.0, 30_000.0, False),
        # Spouse's line under the cap: box 5 above box 3 could raise it.
        (40_000.0, 10_000.0, True),
        # No wages: nothing is estimated.
        (0.0, 0.0, False),
    ],
)
def test_ma_medicare_record_names_the_estimate_where_it_can_matter(
    year, filer_wages, spouse_wages, reported
):
    """Covered wages stand in for Medicare wages (box 5), which is no input."""
    result = evaluate_return(**_ma_split(year, 1_000.0, 0.0, filer_wages, spouse_wages))
    records = [r for r in result.assumptions if r.id == MA_MEDICARE]
    assert bool(records) is reported
    if records:
        assert records[0].value is None
        assert "W-2 box 5" in records[0].text


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("w2_income", "filer_wages", "reported"),
    [
        # Covered wages with no box 1: Medicare is still estimated on them.
        (0.0, 5_000.0, True),
        (0.01, 5_000.0, True),
        # No wages of any kind: nothing is estimated.
        (0.0, 0.0, False),
    ],
)
def test_ma_medicare_record_follows_covered_wages_too(
    year, w2_income, filer_wages, reported
):
    """The record fires on covered wages, not only on w2_income (box 1)."""
    result = evaluate_return(
        year=year,
        filing_status="Married/Joint",
        state="MA",
        w2_income=w2_income,
        filer_self_employment_income=0.0,
        spouse_self_employment_income=50_000.0,
        filer_social_security_wages=filer_wages,
        spouse_social_security_wages=0.0,
    )
    assert (MA_MEDICARE in {r.id for r in result.assumptions}) is reported


@pytest.mark.parametrize("year", [2024, 2025])
def test_ma_no_tax_status_stays_reachable_on_a_split(year):
    """Both spouses' Schedules SE are modelled facts, so No Tax Status can apply."""
    assert (
        _state_line("MA", "ma_1_NTS_UnmodelledFacts", 4_000.0, -1_000.0, year=year) == 0
    )


# Properties -----------------------------------------------------------------

PROFIT = st.integers(min_value=-20_000_00, max_value=150_000_00).map(lambda c: c / 100)
WAGES = st.integers(min_value=0, max_value=200_000_00).map(lambda c: c / 100)
YEAR = st.sampled_from([2024, 2025])


def _split(year, filer, spouse, filer_wages, spouse_wages) -> dict:
    return dict(
        year=year,
        filing_status="Married/Joint",
        eitc_eligible=False,
        w2_income=filer_wages + spouse_wages,
        filer_self_employment_income=filer,
        qbi_is_sstb=False,
        spouse_self_employment_income=spouse,
        filer_social_security_wages=filer_wages,
        spouse_social_security_wages=spouse_wages,
    )


def _evaluate(**inputs):
    """Evaluate a generated return, discarding the two-business refusal."""
    try:
        return evaluate_return(**inputs)
    except UnsupportedInputError as error:
        assume(error.identifier != TWO_BUSINESSES)
        raise


def _uncapped(profit: float) -> float:
    earnings = profit * 0.9235
    return earnings * 0.153 if earnings >= 400 else 0.0


@given(YEAR, PROFIT, PROFIT, WAGES, WAGES)
def test_combined_se_tax_is_at_most_each_spouse_uncapped(
    year, filer, spouse, filer_wages, spouse_wages
):
    """Each spouse's wage base can only lower their own tax."""
    result = _evaluate(**_split(year, filer, spouse, filer_wages, spouse_wages))
    assert result.federal_se_tax <= _uncapped(filer) + _uncapped(spouse) + 1e-6


@given(YEAR, PROFIT, PROFIT, WAGES, WAGES)
def test_swapping_spouses_leaves_the_return_unchanged(
    year, filer, spouse, filer_wages, spouse_wages
):
    """Which spouse is the filer does not matter."""
    forward = _evaluate(**_split(year, filer, spouse, filer_wages, spouse_wages))
    swapped = _evaluate(**_split(year, spouse, filer, spouse_wages, filer_wages))
    assert forward == swapped


@given(
    YEAR,
    st.integers(min_value=0, max_value=150_000_00).map(lambda c: c / 100),
    WAGES,
    WAGES,
    st.floats(min_value=0, max_value=1),
)
def test_moving_covered_wages_onto_the_owner_never_raises_se_tax(
    year, profit, filer_wages, spouse_wages, share
):
    """The owner's own wages use the owner's wage base; the other's never do."""
    moved = round(spouse_wages * share, 2)
    assume(moved <= spouse_wages)
    before = evaluate_return(**_split(year, profit, 0.0, filer_wages, spouse_wages))
    after = evaluate_return(
        **_split(year, profit, 0.0, filer_wages + moved, spouse_wages - moved)
    )
    assert after.federal_se_tax <= before.federal_se_tax + 1e-9


# With other features ---------------------------------------------------------


@pytest.mark.parametrize("year", [2024, 2025])
def test_split_with_a_claimable_spouse_uses_both_schedules_earned_income(year):
    """The dependent worksheet reads Schedule 1 line 15 across both schedules.

    No wage base binds, so the split and the household return agree, and the
    worksheet's limited deduction applies to both.
    """
    common = dict(
        year=year,
        filing_status="Married/Joint",
        eitc_eligible=False,
        taxable_interest=10_000.0,
        spouse_claimable_as_dependent=True,
    )
    split = evaluate_return(
        filer_self_employment_income=10_000.0,
        spouse_self_employment_income=6_000.0,
        **common,
    )
    household = evaluate_return(self_employment_income=16_000.0, **common)
    assert split.federal_taxable_income == household.federal_taxable_income
    assert split.federal_total_tax == household.federal_total_tax
    unlimited = evaluate_return(
        filer_self_employment_income=10_000.0,
        spouse_self_employment_income=6_000.0,
        **(common | {"spouse_claimable_as_dependent": False}),
    )
    assert split.federal_taxable_income > unlimited.federal_taxable_income
    ids = {r.id for r in split.assumptions}
    assert "federal.dependent_filer.joint_return_with_tax" in ids
    assert JOINT_SCHEDULE_SE_ID not in ids


@pytest.mark.parametrize("year", [2024, 2025])
def test_split_with_special_rate_gains_keeps_both_features(year):
    """Special-rate gains and the split compute together, each with its rules."""
    common = dict(
        year=year,
        filing_status="Married/Joint",
        eitc_eligible=False,
        w2_income=40_000.0,
        filer_self_employment_income=30_000.0,
        spouse_self_employment_income=10_000.0,
        filer_social_security_wages=40_000.0,
        spouse_social_security_wages=0.0,
        long_term_capital_gains=50_000.0,
        spouse_claimable_as_dependent=True,
    )
    special = evaluate_return(
        collectibles_gain=20_000.0, unrecaptured_section_1250_gain=10_000.0, **common
    )
    plain = evaluate_return(**common)
    assert special.federal_se_tax == plain.federal_se_tax
    assert special.federal_total_tax >= plain.federal_total_tax
    ids = {r.id for r in special.assumptions}
    assert "federal.schedule_d.lines_18_19.final_amounts_as_supplied" in ids
    assert "federal.dependent_filer.joint_return_with_tax" in ids
    assert JOINT_SCHEDULE_SE_ID not in ids
    with pytest.raises(UnsupportedInputError) as refused:
        evaluate_return(
            collectibles_gain=20_000.0,
            **(common | {"short_term_capital_gains": -1_000.0}),
        )
    assert refused.value.code == "special_rate_gain_with_loss"
    with pytest.raises(ValueError, match="cannot claim any dependents"):
        evaluate_return(num_dependents=1, **common)

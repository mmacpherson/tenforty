"""Structural refusal checks.

Thresholds from Rev. Proc. 2023-34 and 2024-40,
pp. 15 and 17 in https://www.irs.gov/pub/irs-drop/rp-23-34.pdf and
https://www.irs.gov/pub/irs-drop/rp-24-40.pdf respectively.
"""

import pytest

import tenforty as tf


@pytest.mark.parametrize(
    "values,field",
    [
        (dict(self_employment_income=-313_001), "self_employment_income"),
        (
            dict(w2_income=2000, qualified_tips=1000, qualified_overtime=1001),
            "w2_income",
        ),
        (dict(incentive_stock_option_gains=-1), "incentive_stock_option_gains"),
        (dict(w2_income=250000, self_employment_income=5000), "qbi_is_sstb"),
    ],
)
def test_all_entry_points_refuse(values, field):
    """Error policy cannot turn an unsupported input into a number."""
    for policy in ("raise", "warn", "ignore"):
        for call in (tf.evaluate_return, tf.evaluate_returns):
            with pytest.raises(tf.UnsupportedInputError) as exc:
                call(year=2025, on_error=policy, **values)
            assert exc.value.identifier == field
            if call is tf.evaluate_returns:
                assert exc.value.details["row_index"] == 0
    for call in (tf.marginal_rate, tf.marginal_rates, tf.solve_for_income):
        with pytest.raises(tf.UnsupportedInputError) as exc:
            call(
                year=2025,
                **values,
                **({"target_tax": 1000} if call is tf.solve_for_income else {}),
            )
        assert exc.value.identifier == field


@pytest.mark.parametrize(
    "year,loss,qbi", [(2024, 305000, 191950), (2025, 313000, 197300)]
)
@pytest.mark.parametrize(
    "status", ["Single", "Married/Joint", "Married/Sep", "Head_of_House", "Widow(er)"]
)
def test_business_thresholds(year, loss, qbi, status):
    """Only a joint return doubles either limit, with equality admitted."""
    common = dict(year=year, filing_status=status)
    multiplier = 2 if status == "Married/Joint" else 1
    limit = loss * multiplier
    tf.evaluate_return(**common, self_employment_income=-limit)
    with pytest.raises(tf.UnsupportedInputError, match="Form 461"):
        tf.evaluate_return(**common, self_employment_income=-limit - 0.01)
    # No SE tax at $100. Force a zero itemized deduction so the pre-QBI
    # amount is simply interest plus profit.
    business = dict(
        **common, standard_or_itemized="Itemized", self_employment_income=100
    )
    interest = qbi * multiplier - 100
    tf.evaluate_return(**business, taxable_interest=interest)
    high = dict(**business, taxable_interest=interest + 0.01)
    with pytest.raises(tf.UnsupportedInputError, match="qbi_is_sstb") as exc:
        tf.evaluate_return(**high)
    assert exc.value.code == "required_fact"
    for answer in (False, True):
        tf.evaluate_return(**high, qbi_is_sstb=answer)
        tf.evaluate_returns(**high, qbi_is_sstb=answer)
    tf.evaluate_return(**common, taxable_interest=500000, self_employment_income=-100)


def test_split_losses_and_unclassified_losses():
    """Net both businesses before screening potential business losses."""
    common = dict(
        year=2025,
        filing_status="Married/Joint",
        filer_self_employment_income=1000,
        spouse_self_employment_income=-627000,
    )
    tf.evaluate_return(**common)
    for field in (
        "rental_income",
        "schedule_1_income",
        "spouse_self_employment_income",
    ):
        with pytest.raises(tf.UnsupportedInputError) as exc:
            tf.evaluate_return(**(common | {field: common.get(field, 0) - 0.01}))
        assert exc.value.identifier == field


def test_wages_include_both_amounts_at_equality():
    """Decimal equality must survive binary addition noise."""
    tf.evaluate_return(
        year=2025, w2_income=0.3, qualified_tips=0.1, qualified_overtime=0.2
    )


def test_solve_checks_business_type_at_answer():
    """A valid seed cannot authorize an unsupported solved income."""
    args = dict(
        year=2025,
        self_employment_income=100,
        output="federal_adjusted_gross_income",
        target_tax=250000,
    )
    with pytest.raises(tf.UnsupportedInputError, match="qbi_is_sstb"):
        tf.solve_for_income(**args)
    tf.solve_for_income(**args, qbi_is_sstb=False)


def test_unanswered_service_flag():
    """A null answer asks the same question as omission, per row."""
    low = dict(year=2025, self_employment_income=5000)
    high = dict(year=2025, self_employment_income=260000)
    for call in (
        tf.evaluate_return,
        tf.marginal_rate,
        tf.marginal_rates,
        tf.solve_for_income,
    ):
        extra = (
            {"target_tax": 10000, "output": "federal_adjusted_gross_income"}
            if call is tf.solve_for_income
            else {}
        )
        assert call(**low, **extra, qbi_is_sstb=None) == call(**low, **extra)
        for answer in ({}, {"qbi_is_sstb": None}):
            with pytest.raises(tf.UnsupportedInputError) as error:
                call(**high, **extra, **answer)
            assert error.value.identifier == "qbi_is_sstb"
    batch = dict(year=2025, mode="zip", self_employment_income=[5000, 260000])
    tf.evaluate_returns(**batch, qbi_is_sstb=[None, False])
    with pytest.raises(tf.UnsupportedInputError) as error:
        tf.evaluate_returns(**batch, qbi_is_sstb=[False, None])
    assert error.value.identifier == "qbi_is_sstb"
    assert error.value.details["row_index"] == 1

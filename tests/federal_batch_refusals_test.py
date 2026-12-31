"""Atomic reporting of 2026 estimate refusals across groups and worksheet stages."""

import pytest
from pydantic import ValidationError

import tenforty as tf
from tenforty.federal import projection
from tenforty.federal.refusals import MISSING, OUTSIDE, PENDING

pytestmark = pytest.mark.requires_graph


def _entry(index, code, identifier):
    return dict(row_index=index, code=code, identifier=identifier)


@pytest.mark.parametrize("policy", ["raise", "warn", "ignore"])
def test_zip_preserves_first_error_and_collects_both_stages(policy):
    """A late limit in the first state precedes questions in later rows."""
    args = dict(year=2026, mode="zip", on_error=policy)
    with pytest.raises(tf.UnsupportedReturnError) as single:
        tf.evaluate_returns(
            **args, state="WA", w2_income=700000, state_and_local_taxes=1
        )
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        tf.evaluate_returns(
            **args,
            state=["WA", "AK", "WA", "AK"],
            w2_income=[700000, 50000, 50000, 55000],
            state_and_local_taxes=[1, 0, 0, 0],
            filer_claimable_as_dependent=[False, True, False, False],
            taxable_interest=[0, 3000, 0, 0],
            pensions=[0, 0, 0, 1],
        )
    first = caught.value
    assert str(first) == str(single.value)
    assert (first.code, first.identifier) == (PENDING, "standard_or_itemized")
    assert first.details == dict(
        stage="evaluate",
        row_index=0,
        refusals=[
            _entry(0, PENDING, "standard_or_itemized"),
            _entry(1, OUTSIDE, "filer_claimable_as_dependent"),
            _entry(3, MISSING, "taxable_pensions"),
        ],
    )


def test_cross_repeated_groups_and_axes():
    """Each state occurrence contributes a complete wages-by-pensions block."""
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        tf.evaluate_returns(
            year=2026,
            mode="cross",
            state=["WA", "AK", "WA"],
            w2_income=[50000, 700000],
            state_and_local_taxes=1,
            pensions=[0, 1],
        )
    assert caught.value.details["row_index"] == 1
    assert caught.value.details["refusals"] == [
        entry
        for base in (0, 4, 8)
        for entry in (
            _entry(base + 1, MISSING, "taxable_pensions"),
            _entry(base + 2, PENDING, "standard_or_itemized"),
            _entry(base + 3, MISSING, "taxable_pensions"),
        )
    ]


def test_mixed_year_zip_keeps_original_positions():
    """A released year interleaved between two groups occupies its own row."""
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        tf.evaluate_returns(mode="zip", year=[2026, 2025, 2026], pensions=[1, 0, 2])
    assert caught.value.details["refusals"] == [
        _entry(i, MISSING, "taxable_pensions") for i in (0, 2)
    ]


def test_large_batch_projects_each_position_once(monkeypatch):
    """Collect early and late failures without retrying estimates or returning partial data."""
    real = projection._prepare_projection
    seen = []

    def prepared(*args, **kwargs):
        seen.append(kwargs["w2_income"])
        return real(*args, **kwargs)

    wages = list(range(700000, 701000))
    monkeypatch.setattr(projection, "_prepare_projection", prepared)
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        tf.evaluate_returns(
            year=2026,
            mode="zip",
            w2_income=wages,
            state=["WA", "FL"] * 500,
            pensions=[1, 0, 0, 0] * 250,
            state_and_local_taxes=[0, 0, 1, 0] * 250,
        )
    assert seen == wages
    assert caught.value.details["refusals"] == [
        _entry(i, MISSING, "taxable_pensions")
        if i % 4 == 0
        else _entry(i, PENDING, "standard_or_itemized")
        for i in range(0, len(wages), 2)
    ]


def test_later_invalid_input_takes_precedence():
    """Invalid input never turns into an estimate scope limitation."""
    with pytest.raises(ValidationError, match="w2_income"):
        tf.evaluate_returns(
            year=2026, mode="zip", w2_income=[700000, -1], state_and_local_taxes=[1, 0]
        )


def test_routing_precedes_estimation():
    """The state/year failure remains separate from supported-route refusals."""
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        tf.evaluate_returns(year=2026, mode="zip", state=["WA", "NJ"], pensions=[1, 0])
    assert caught.value.code == "state_year_unavailable"
    assert "refusals" not in caught.value.details


def test_internal_exception_is_not_a_refusal(monkeypatch):
    """An earlier missing fact must not mask a later engine failure."""

    def broken(*args, **kwargs):
        raise RuntimeError("engine failure")

    monkeypatch.setattr(projection, "_result", broken)
    with pytest.raises(RuntimeError, match="engine failure"):
        tf.evaluate_returns(year=2026, mode="zip", pensions=[100, 0])


def test_scalar_has_no_row_list():
    """Only batch errors describe positions."""
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        tf.evaluate_return(year=2026, pensions=1)
    assert caught.value.code == MISSING
    assert "refusals" not in caught.value.details


@pytest.mark.parametrize("year", [2024, 2025])
def test_released_batches_preserve_first_refusal(year):
    """Released graph support errors retain their original payload."""
    with pytest.raises(tf.UnsupportedInputError) as caught:
        tf.evaluate_returns(
            year=year,
            mode="zip",
            backend="graph",
            short_term_capital_gains=[0, -1, -2],
            long_term_capital_gains=1000,
            collectibles_gain=1,
        )
    assert caught.value.code == "special_rate_gain_with_loss"
    assert "refusals" not in caught.value.details


def test_discover_batch_details():
    """Expose recovery information through the function and discovery guide."""
    for text in (
        tf.evaluate_returns.__doc__,
        " ".join(tf.guide(year=2026).limitations),
    ):
        assert all(
            k in text
            for k in ('details["refusals"]', "row_index", "code", "identifier")
        )


@pytest.mark.parametrize("mode", ["zip", "cross"])
def test_supported_batch_keeps_row_order_and_scalar_values(mode):
    """A repeated state and mixed years preserve row order and every result field."""
    from itertools import product

    years = [2026, 2025, 2026]
    states = ["WA", "AK", "WA"]
    wages = [45100, 60100, 75200]
    result = tf.evaluate_returns(mode=mode, year=years, state=states, w2_income=wages)
    combos = (
        product(years, states, wages)
        if mode == "cross"
        else zip(years, states, wages, strict=True)
    )
    for row, (year, state, wage) in zip(
        result.iter_rows(named=True), combos, strict=True
    ):
        assert (row["year"], row["state"], row["w2_income"]) == (year, state, wage)
        expected = tf.evaluate_return(year=year, state=state, w2_income=wage)
        for name, value in expected.model_dump(exclude={"assumptions"}).items():
            assert row[name] == value
        assert row["assumptions"] == [
            record.to_json() for record in expected.assumptions
        ]

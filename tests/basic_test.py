# ruff: noqa: D100, D103
import pytest

from tenforty.backends import OTSBackend
from tenforty.core import prefix_keys
from tenforty.models import (
    OTSFilingStatus,
    OTSState,
)
from tenforty.ots_state_gaps import ots_state_input_gap
from tests.fixtures.ots_reference import evaluate_return

from .fixtures.helpers import is_state_supported


def test_prefix_keys():
    test_cases = [
        (
            {"key1": "value1", "key2": "value2"},
            "test",
            {"test_key1": "value1", "test_key2": "value2"},
        ),
        ({}, "test", {}),
        (
            {"key1": "value1", "key2": "value2"},
            "",
            {"key1": "value1", "key2": "value2"},
        ),
    ]

    for test_input, prefix, expected in test_cases:
        assert prefix_keys(test_input, prefix) == expected


@pytest.mark.requires_ots
def test_basic_evaluation():
    """Make sure the lights are on."""
    for year in OTSBackend.supported_years:
        for state in OTSState:
            for filing_status in OTSFilingStatus:
                if not is_state_supported(year, state, filing_status):
                    continue
                result = evaluate_return(
                    year=year,
                    state=state,
                    filing_status=filing_status,
                    w2_income=100_000,
                    backend="ots",
                )

                assert result.federal_total_tax > 5000
                if any(
                    ots_state_input_gap(name, year, state)
                    for name in ("short_term_capital_gains", "long_term_capital_gains")
                ):
                    continue

                result_short = evaluate_return(
                    year=year,
                    state=state,
                    filing_status=filing_status,
                    w2_income=100_000,
                    short_term_capital_gains=50_000,
                    backend="ots",
                )

                result_long = evaluate_return(
                    year=year,
                    state=state,
                    filing_status=filing_status,
                    w2_income=100_000,
                    long_term_capital_gains=50_000,
                    backend="ots",
                )

                assert (
                    result.federal_total_tax
                    < result_long.federal_total_tax
                    < result_short.federal_total_tax
                )

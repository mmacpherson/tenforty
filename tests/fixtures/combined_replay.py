"""Differential checks on the same evidence rows used for line assertions."""

import pytest

from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.development_preparation import (
    SCALAR,
    CombinedFacts,
    _prepare,
    _result,
)


def check_combined_replay(loaded, facts, **kwargs):
    """Compare all assignments before evaluation, including on guarded returns."""
    bound = SCALAR.bind(**kwargs)
    bound.apply_defaults()
    combined = CombinedFacts.from_legacy(facts)
    try:
        legacy = _prepare(loaded, facts, bound.arguments)
    except DevelopmentRefusalError as error:
        with pytest.raises(DevelopmentRefusalError) as other:
            _prepare(loaded, combined, bound.arguments)
        assert (other.value.stage, other.value.field) == (error.stage, error.field)
        return
    prepared = _prepare(loaded, combined, bound.arguments)
    assert prepared.node_inputs == legacy.node_inputs
    assert prepared == legacy
    try:
        result = _result(loaded, legacy)
    except DevelopmentRefusalError as error:
        with pytest.raises(DevelopmentRefusalError) as other:
            _result(loaded, prepared)
        assert (other.value.stage, other.value.field) == (error.stage, error.field)
        return
    assert _result(loaded, prepared).model_dump() == result.model_dump()

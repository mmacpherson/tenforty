"""Expect the public route's warning for explicit OTS on a deprecated tax year.

``pyproject.toml`` makes ``OTSBackendDeprecationWarning`` an error in the test
suite, so a test that reaches OTS for those years through the public route,
rather than ``tests/fixtures/ots_reference``, must say so with
``explicit_ots_warning``.
"""

from __future__ import annotations

from contextlib import AbstractContextManager, nullcontext

import pytest

from tenforty._ots_extension import OTS_RETIRING_FROM_YEAR
from tenforty.models import OTSBackendDeprecationWarning


def _deprecated(year: object) -> bool:
    years = year if isinstance(year, list | tuple) else [year]
    return any(int(getattr(y, "value", y)) >= OTS_RETIRING_FROM_YEAR for y in years)


def explicit_ots_warning(
    backend: object = "ots", year: object = OTS_RETIRING_FROM_YEAR
) -> AbstractContextManager:
    """Require the warning when ``backend="ots"`` covers a deprecated year, else nothing."""
    if backend == "ots" and _deprecated(year):
        return pytest.warns(OTSBackendDeprecationWarning, match="will stop working")
    return nullcontext()

"""Find the compiled OTS extensions, which a graph-only install does not have.

OTS is compiled into one extension module per group of tax years, listed in
the generated ``_ots_modules.OTS_MODULE_YEARS``; ``tenforty.otslib`` is the
first. Each module's sources live in a same-named directory under
``src/tenforty/`` with no ``__init__.py``. Without the compiled module,
``import tenforty.otslib`` still succeeds: it imports that directory as an
empty namespace package. So availability is decided by each module's loader,
never by whether the import succeeds.
"""

from __future__ import annotations

import importlib
import importlib.machinery
import importlib.util
import platform
from functools import cache
from types import ModuleType
from typing import Any

from ._ots_modules import OTS_MODULE_YEARS
from .models import BackendUnavailableError

OTS_MODULE = "tenforty.otslib"

OTS_RETIRING_FROM_YEAR = min(
    year
    for name, years in OTS_MODULE_YEARS.items()
    if name != OTS_MODULE
    for year in years
)
"""The first tax year of the second OTS module: explicit OTS from it is deprecated.

The first release that supports tax year 2026 stops running OTS for this year
and later; ``backend="ots"`` for them warns until then.
"""

WINDOWS_REASON = (
    "tenforty on Windows ships the graph backend only, because OpenTaxSolver "
    "does not run reliably on Windows (docs/windows-build-research.md)"
)
GRAPH_ONLY_REASON = (
    "this tenforty install has no compiled OTS extension; it was built "
    "graph-only (TENFORTY_GRAPH_ONLY=1)"
)


def _is_extension_module(name: str) -> bool:
    try:
        spec = importlib.util.find_spec(name)
    except (ImportError, ValueError):
        return False
    return spec is not None and isinstance(
        spec.loader, importlib.machinery.ExtensionFileLoader
    )


@cache
def ots_extension_installed() -> bool:
    """Whether every compiled OTS extension module is installed."""
    return all(_is_extension_module(name) for name in OTS_MODULE_YEARS)


def ots_unavailable_reason() -> str:
    """Why this install has no OTS backend."""
    if platform.system() == "Windows":
        return WINDOWS_REASON
    return GRAPH_ONLY_REASON


def _require_ots() -> None:
    if not ots_extension_installed():
        raise BackendUnavailableError(
            f"The OTS backend is not available: {ots_unavailable_reason()}."
        )


def ots_module_name(year: Any) -> str:
    """Name the OTS extension module that holds ``year``.

    A year no module holds goes to ``tenforty.otslib``, whose
    ``_evaluate_form`` rejects it as an unknown year/form combination.
    """
    for name, years in OTS_MODULE_YEARS.items():
        if year in years:
            return name
    return OTS_MODULE


def load_ots_module(year: Any) -> ModuleType:
    """Return the compiled OTS extension that holds ``year``, or raise if absent."""
    _require_ots()
    return importlib.import_module(ots_module_name(year))


class OtsLibrary:
    """Run an OTS form in whichever compiled extension holds its tax year.

    ``_evaluate_form`` takes the arguments of each extension's
    ``_evaluate_form`` and passes them through unchanged.
    """

    def _evaluate_form(self, year: Any, *args: Any, **kwargs: Any) -> str:
        return load_ots_module(year)._evaluate_form(year, *args, **kwargs)


_OTS_LIBRARY = OtsLibrary()


def load_otslib() -> OtsLibrary:
    """Return the year-dispatching OTS library, or raise if this install lacks OTS."""
    _require_ots()
    return _OTS_LIBRARY

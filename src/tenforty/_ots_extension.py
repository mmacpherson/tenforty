"""Find the compiled OTS extensions, which a graph-only install does not have.

The package ships OTS compiled into the extension modules listed in the
generated ``_ots_modules.OTS_MODULE_YEARS``: ``tenforty.otslib``, for tax years
2018-2023. An evaluation finds the module for its year in the active OTS
catalog (``_ots_catalog``). Each module's sources live in a same-named
directory under ``src/tenforty/`` with no ``__init__.py``. Without the compiled
module, ``import tenforty.otslib`` still succeeds in a source tree: it imports
that directory as an empty namespace package. So availability is decided by
each module's loader, never by whether the import succeeds.
"""

from __future__ import annotations

import importlib
import importlib.machinery
import importlib.util
import platform
from functools import cache
from types import ModuleType
from typing import Any

from ._ots_catalog import ots_catalog
from ._ots_modules import OTS_MODULE_YEARS
from .models import BackendUnavailableError

OTS_MODULE = "tenforty.otslib"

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
    """Name the OTS extension module that holds ``year`` in the active catalog.

    A year no module holds goes to ``tenforty.otslib``, whose
    ``_evaluate_form`` rejects it as an unknown year/form combination.
    """
    return ots_catalog().module_name(year) or OTS_MODULE


def load_ots_module(year: Any) -> ModuleType:
    """Return the compiled OTS extension that holds ``year``, or raise if absent."""
    _require_ots()
    name = ots_module_name(year)
    if name not in OTS_MODULE_YEARS and not _is_extension_module(name):
        raise BackendUnavailableError(
            f"The OTS extension module {name} for tax year {year} is not built "
            "in this install."
        )
    return importlib.import_module(name)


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

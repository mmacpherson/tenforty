"""The tests' OTS for tax years the package does not ship, and their one entry to it.

The package runs OTS for tax years before ``OTS_REFERENCE_FROM_YEAR`` only;
from that year the graph backend is the only engine, and ``backend="ots"``
refuses. The tests keep OTS for the later years as a reference for the graph
backend. It is made of:

- the test-only extension ``tenforty.otslib_from2024``, which a development
  checkout builds and no wheel or sdist carries;
- its generated form templates and module map (``_ots_form_models``,
  ``_ots_modules``, written by ``ots/amalgamate.py``);
- tenforty's maps onto those programs (``maps``).

``REFERENCE_OTS`` is the shipped OTS catalog extended with those years.
``evaluate_return``, ``evaluate_returns``, ``evaluate_form`` and
``evaluate_natural_input_form`` are drop-in equivalents of the public
functions of the same name: same signature, same return type. A call that runs
OTS on a reference year runs the public function under ``REFERENCE_OTS``,
where OTS covers the year again; any other call goes to the public function
unchanged.
"""

from __future__ import annotations

import inspect
from collections.abc import Iterator
from contextlib import contextmanager
from typing import Any

import polars as pl

import tenforty
from tenforty import core
from tenforty._ots_catalog import SHIPPED_OTS, OtsCatalog, use_ots_catalog
from tenforty._ots_extension import _is_extension_module, ots_extension_installed
from tenforty.models import (
    BackendUnavailableError,
    InterpretedTaxReturn,
    NaturalFormMapping,
    _ots_form,
    build_subordinate_config,
)

from . import _ots_form_models, _ots_modules, maps

REFERENCE_MODULE_YEARS: dict[str, tuple[int, ...]] = dict(_ots_modules.OTS_MODULE_YEARS)
"""The test-only OTS extension modules and the tax years each holds."""

OTS_REFERENCE_FROM_YEAR = min(
    year for years in REFERENCE_MODULE_YEARS.values() for year in years
)
"""The first tax year whose OTS only the tests run."""

REFERENCE_YEARS = tuple(
    sorted(year for years in REFERENCE_MODULE_YEARS.values() for year in years)
)

REFERENCE_OTS: OtsCatalog = SHIPPED_OTS.extended(
    OtsCatalog(
        module_years=REFERENCE_MODULE_YEARS,
        forms={
            (form.year, form.form_id): form
            for form in map(_ots_form, _ots_form_models.OTS_FORM_CONFIG)
        },
        natural={
            (entry["year"], entry["form_id"]): NaturalFormMapping(**entry)
            for entry in maps.NATURAL_FORM_ENTRIES
        },
        subordinate=build_subordinate_config(maps.SUBORDINATE_FORM_ENTRIES),
        qbi_thresholds=maps.QBI_THRESHOLDS,
        refused_returns=maps.REFUSED_RETURNS,
    )
)
"""Every OTS year the tests run: the shipped years and the reference years."""


def reference_installed() -> bool:
    """Whether the shipped OTS and every test-only OTS module are built here."""
    return ots_extension_installed() and all(
        _is_extension_module(name) for name in REFERENCE_MODULE_YEARS
    )


@contextmanager
def reference() -> Iterator[OtsCatalog]:
    """Run the block with OTS covering the reference years, or raise if not built."""
    if not reference_installed():
        missing = ", ".join(REFERENCE_MODULE_YEARS)
        raise BackendUnavailableError(
            f"The tests' OTS reference ({missing}) is not built in this install: "
            "a development checkout builds it (uv sync, or make env-full); a "
            "wheel never carries it."
        )
    with use_ots_catalog(REFERENCE_OTS) as catalog:
        yield catalog


_RETURN_SIGNATURE = inspect.signature(tenforty.evaluate_return)
_RETURNS_SIGNATURE = inspect.signature(tenforty.evaluate_returns)


def _from_reference_year(year: object) -> bool:
    try:
        return int(getattr(year, "value", year)) >= OTS_REFERENCE_FROM_YEAR
    except (TypeError, ValueError, OverflowError):
        return False


def _runs_reference(signature: inspect.Signature, args: tuple, kwargs: dict) -> bool:
    """Whether the call runs OTS on a reference year."""
    try:
        bound = signature.bind(*args, **kwargs)
    except TypeError:
        return False
    bound.apply_defaults()
    year = bound.arguments["year"]
    years = year if isinstance(year, list) else [year]
    return bound.arguments.get("backend", "ots") == "ots" and any(
        map(_from_reference_year, years)
    )


def evaluate_return(*args: Any, **kwargs: Any) -> InterpretedTaxReturn:
    """``tenforty.evaluate_return``, with OTS covering the reference years."""
    if not _runs_reference(_RETURN_SIGNATURE, args, kwargs):
        return tenforty.evaluate_return(*args, **kwargs)
    with reference():
        return tenforty.evaluate_return(*args, **kwargs)


def evaluate_returns(*args: Any, **kwargs: Any) -> pl.DataFrame:
    """``tenforty.evaluate_returns``, with OTS covering the reference years."""
    if not _runs_reference(_RETURNS_SIGNATURE, args, kwargs):
        return tenforty.evaluate_returns(*args, **kwargs)
    with reference():
        return tenforty.evaluate_returns(*args, **kwargs)


_FORM_SIGNATURE = inspect.signature(core.evaluate_form)
_NATURAL_SIGNATURE = inspect.signature(core.evaluate_natural_input_form)


def evaluate_form(*args: Any, **kwargs: Any) -> dict[str, dict[str, Any] | None]:
    """``tenforty.core.evaluate_form``, with OTS covering the reference years."""
    if not _runs_reference(_FORM_SIGNATURE, args, kwargs):
        return core.evaluate_form(*args, **kwargs)
    with reference():
        return core.evaluate_form(*args, **kwargs)


def evaluate_natural_input_form(*args: Any, **kwargs: Any) -> dict[str, Any]:
    """``tenforty.core.evaluate_natural_input_form``, covering the reference years."""
    if not _runs_reference(_NATURAL_SIGNATURE, args, kwargs):
        return core.evaluate_natural_input_form(*args, **kwargs)
    with reference():
        return core.evaluate_natural_input_form(*args, **kwargs)


evaluate_return.__signature__ = _RETURN_SIGNATURE
evaluate_returns.__signature__ = _RETURNS_SIGNATURE
evaluate_form.__signature__ = _FORM_SIGNATURE
evaluate_natural_input_form.__signature__ = _NATURAL_SIGNATURE

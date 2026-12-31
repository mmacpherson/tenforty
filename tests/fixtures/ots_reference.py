"""The tests' one entry for running OTS on a return, whatever its tax year.

The shipped library is to stop running OTS from the first tax year of its
second compiled OTS module (``tenforty.otslib_from2024``), where the graph
backend computes every return. The tests keep OTS there as a reference for the
graph backend, so they reach it through ``evaluate_return`` and
``evaluate_returns`` here, never through the public ``backend="ots"`` route.

Each is a drop-in equivalent of the public call of the same name: same
signature, same return type. A call that does not ask for ``backend="ots"`` on a
year from ``OTS_REFERENCE_FROM_YEAR`` goes to the public function unchanged.
One that does runs the private evaluation the public call runs after routing,
with the route fixed to what ``backend="ots"`` selects: OTS where it serves the
return, and the same refusal otherwise.
``tests/ots_reference_equivalence_test.py`` checks that, while the public
route exists, the two give the same results, warnings and exceptions.
"""

from __future__ import annotations

import inspect
from typing import Any

import polars as pl

import tenforty
from tenforty import core, routing
from tenforty._ots_extension import OTS_MODULE
from tenforty._ots_modules import OTS_MODULE_YEARS
from tenforty.models import InterpretedTaxReturn

OTS_REFERENCE_FROM_YEAR = min(
    year
    for name, years in OTS_MODULE_YEARS.items()
    if name != OTS_MODULE
    for year in years
)
"""The first tax year whose OTS runs from the tests' entry rather than the public route."""

_RETURN_SIGNATURE = inspect.signature(tenforty.evaluate_return)
_RETURNS_SIGNATURE = inspect.signature(tenforty.evaluate_returns)


def _from_reference_year(year: object) -> bool:
    try:
        return int(getattr(year, "value", year)) >= OTS_REFERENCE_FROM_YEAR
    except (TypeError, ValueError, OverflowError):
        return False


def _ots_route(allow_unvalidated: Any) -> core.Route:
    """Select what ``backend="ots"`` selects, without the public routing decision.

    A year before ``OTS_REFERENCE_FROM_YEAR`` still goes through the public
    decision, so a mixed-year batch routes its earlier years as the public call does.
    """

    def route(year: object, state: object) -> routing.Engine:
        if not _from_reference_year(year):
            return routing.select_backend(
                "ots", year, state, allow_unvalidated=allow_unvalidated
            )
        routing._require_bool_allow_unvalidated(allow_unvalidated)
        return routing._ots_choice(
            routing._year_value(year), routing._state_value(state)
        )

    return route


def _reference_arguments(
    signature: inspect.Signature, args: tuple, kwargs: dict
) -> dict[str, Any] | None:
    """Return the call's arguments if it runs OTS on a reference year, else None."""
    try:
        bound = signature.bind(*args, **kwargs)
    except TypeError:
        return None
    supplied = frozenset(bound.arguments)
    bound.apply_defaults()
    arguments = dict(bound.arguments)
    arguments["supplied"] = supplied
    year = arguments["year"]
    years = year if isinstance(year, list) else [year]
    if arguments["backend"] != "ots" or not any(map(_from_reference_year, years)):
        return None
    del arguments["backend"]
    arguments["route"] = _ots_route(arguments.pop("allow_unvalidated"))
    return arguments


def evaluate_return(*args: Any, **kwargs: Any) -> InterpretedTaxReturn:
    """``tenforty.evaluate_return``, with OTS on reference years off the public route."""
    arguments = _reference_arguments(_RETURN_SIGNATURE, args, kwargs)
    if arguments is None:
        return tenforty.evaluate_return(*args, **kwargs)
    return core._evaluate_return(**arguments)


def evaluate_returns(*args: Any, **kwargs: Any) -> pl.DataFrame:
    """``tenforty.evaluate_returns``, with OTS on reference years off the public route."""
    arguments = _reference_arguments(_RETURNS_SIGNATURE, args, kwargs)
    if arguments is None:
        return tenforty.evaluate_returns(*args, **kwargs)
    return core._evaluate_returns(**arguments)


evaluate_return.__signature__ = _RETURN_SIGNATURE
evaluate_returns.__signature__ = _RETURNS_SIGNATURE

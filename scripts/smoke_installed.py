"""Smoke-check an installed tenforty: its native backends load and evaluate.

Run against a wheel or sdist install, never the source tree:

    python scripts/smoke_installed.py
    python scripts/smoke_installed.py --expect-backends graph   # graph-only build

Every install refuses OTS for the graph-only tax years (2024 on) on every
public route, with ``UnsupportedReturnError`` code ``"graph_only_year"``,
whatever ``on_error`` says, and ships no OTS module for those years. A
graph-only build must also ship no OTS module (``otslib*``) at all and refuse
every other OTS route with ``BackendUnavailableError``.

Every year a backend advertises is evaluated on a federal-only and a state
return through the explicit ``backend=`` API. The checks are structural (finite,
positive tax on a taxable wage return, total equals federal plus state); they
are not tax-value expectations.
"""

from __future__ import annotations

import argparse
import importlib.util
import inspect
import math
import sys
from collections.abc import Callable
from pathlib import Path

SOURCE_TREE = Path(__file__).resolve().parents[1]

EXPECTED_BACKENDS = {
    "ots,graph": frozenset({"ots", "graph"}),
    "graph": frozenset({"graph"}),
}
REQUIRED_YEARS = {
    "graph": frozenset({2024, 2025, 2026}),
    "ots": frozenset(range(2018, 2024)),
}
GRAPH_ONLY_YEARS = (2024, 2025, 2026)
GRAPH_ONLY_YEAR_CODE = "graph_only_year"
ON_ERROR_POLICIES = ("raise", "warn", "ignore")
SMOKE_STATES = {"ots": "CA", "graph": "IL"}
"""A state each backend computes; IL is in graph scope, so graph takes it as is."""
SMOKE_RETURN = {"filing_status": "Single", "w2_income": 75_000.0}


class SmokeFailure(AssertionError):
    """An installed-artifact check failed."""


def _require(condition: bool, message: str) -> None:
    if not condition:
        raise SmokeFailure(message)


def _check_installed_location(allow_source_tree: bool) -> None:
    import tenforty

    location = Path(tenforty.__file__).resolve()
    if allow_source_tree:
        return
    _require(
        not location.is_relative_to(SOURCE_TREE),
        f"tenforty imported from the source tree ({location}), not an installed artifact",
    )


def _check_guides() -> None:
    import pydoc
    from importlib.resources import files

    import tenforty

    help_text = pydoc.plain(pydoc.render_doc(tenforty))
    _require(
        "tf.guide(year=2025)" in help_text, "Package help omitted the offline guide"
    )
    start = files(tenforty).joinpath("AGENTS_START_HERE.md")
    _require(start.is_file(), "Missing AGENTS_START_HERE.md")
    _require(tenforty.guide().states[2026], "Missing coverage index")
    _require(not tenforty.check(year=2026, state="OH").ok, "Missing state refusal")
    skill = files(tenforty).joinpath(".agents/skills/tenforty/SKILL.md")
    _require(skill.is_file(), "Missing bundled tenforty skill")
    for year in (2024, 2025):
        guide = tenforty.guide(year=year, state="IN")
        _require(
            guide.county_code("Tippecanoe") == 79, f"Missing CT-40 lookup for {year}"
        )


def _check_return(result, *, backend: str, year: int, state: str | None) -> None:
    label = f"{backend} {year} {state or 'federal'}"
    for field, value in result.model_dump(exclude={"assumptions"}).items():
        # None is a rate the return does not define; NaN marks a failed return.
        if value is None:
            continue
        _require(math.isfinite(value), f"{label}: {field} is not finite ({value})")
    _require(result.federal_total_tax > 0, f"{label}: no federal tax on $75k wages")
    if state is not None:
        _require(result.state_total_tax > 0, f"{label}: no state tax on $75k wages")
    _require(
        math.isclose(
            result.total_tax,
            result.federal_total_tax + result.state_total_tax,
            abs_tol=0.01,
        ),
        f"{label}: total_tax is not federal plus state",
    )


def _check_development_isolation() -> None:
    """Test the imported wheel, including its actual native method inventory."""
    from pydantic import ValidationError

    import tenforty as tf
    from tenforty import form_manifest, graphlib
    from tenforty.graphlib import _graphlib

    _require(2026 not in form_manifest.manifest_years(), "2026 manifest advertised")
    _require(importlib.util.find_spec("tenforty.__main__") is None, "Unexpected CLI")
    for runtime, expected in (
        (graphlib.Runtime, {"_decision_trace"}),
        (
            _graphlib._ExactRuntime,
            {"_decision_trace", "_planning_rate", "_planning_rates", "_solve_2026"},
        ),
    ):
        methods = {
            "_decision_trace",
            "_planning_rate",
            "_planning_rates",
            "_solve_2026",
        }
        _require(
            methods.intersection(dir(runtime)) == expected, f"Check {runtime} methods"
        )
    result = tf.evaluate_return(year=2026, **SMOKE_RETURN)
    _require(
        result.total_tax
        == tf.evaluate_returns(year=2026, **SMOKE_RETURN)["total_tax"][0],
        "2026 batch",
    )
    _require(
        tf.marginal_rate(year=2026, **SMOKE_RETURN)
        == tf.marginal_rates(year=2026, **SMOKE_RETURN)["w2_income"],
        "2026 rates",
    )
    _require(tf.guide(year=2026).year == 2026, "2026 guide")
    for code in "AK FL NV SD TN TX WA WY".split():
        resident = tf.evaluate_return(year=2026, state=code, **SMOKE_RETURN)
        _require(
            resident.total_tax == result.total_tax and resident.state_total_tax == 0,
            f"2026 {code}",
        )
    for operation, error, kwargs in (
        (tf.evaluate_return, ValidationError, {}),
        (tf.evaluate_returns, tf.UnsupportedReturnError, {}),
        (tf.marginal_rate, ValidationError, {}),
        (tf.marginal_rates, ValidationError, {}),
        (tf.solve_for_income, ValidationError, {"target_tax": 1}),
        (tf.guide, tf.UnsupportedReturnError, {}),
    ):
        try:
            operation(year=2027, **kwargs)
        except error as exc:
            _require("2027" in str(exc), f"{operation} omitted the year")
        else:
            raise SmokeFailure(f"{operation} accepted 2027")


def _check_backend(backend_name: str) -> list[str]:
    from tenforty import evaluate_return
    from tenforty.backends import get_backend

    required = REQUIRED_YEARS[backend_name]
    advertised = frozenset(
        get_backend(backend_name, year=max(required)).supported_years
    )
    missing = required - advertised
    _require(not missing, f"{backend_name} no longer advertises {sorted(missing)}")
    _require(
        backend_name == "graph" or not advertised & set(GRAPH_ONLY_YEARS),
        f"{backend_name} advertises a graph-only year: {sorted(advertised)}",
    )

    checked = []
    for year in sorted(advertised):
        for state in (None,) if year == 2026 else (None, SMOKE_STATES[backend_name]):
            result = evaluate_return(
                year=year, state=state, backend=backend_name, **SMOKE_RETURN
            )
            _check_return(result, backend=backend_name, year=year, state=state)
            checked.append(f"{backend_name} {year} {state or 'federal'}")
    return checked


def _check_auto_route(backends: frozenset[str]) -> str:
    from tenforty import evaluate_return

    backend_parameter = inspect.signature(evaluate_return).parameters["backend"]
    if "auto" not in str(backend_parameter.annotation):
        return "auto route: backend='auto' not offered by this version; skipped"
    years = frozenset().union(*(REQUIRED_YEARS[backend] for backend in backends))
    for year in sorted(years):
        result = evaluate_return(year=year, backend="auto", **SMOKE_RETURN)
        _check_return(result, backend="auto", year=year, state=None)
    return "auto route: backend='auto' evaluated every required year"


def _check_default_route(backends: frozenset[str]) -> str:
    from tenforty import evaluate_return, evaluate_returns
    from tenforty.backends import get_backend

    choice = "auto"
    engine = "graph"
    for state in (None, SMOKE_STATES[engine]):
        args = dict(year=2025, state=state, **SMOKE_RETURN)
        result = evaluate_return(**args)
        _check_return(result, backend=engine, year=2025, state=state)
        _require(
            result == evaluate_return(**args, backend=choice),
            f"default {state or 'federal'} differs from backend={choice!r}",
        )
        _require(
            get_backend(year=2025, state=state).name == engine,
            "get_backend's default differs from the install's evaluation default",
        )
        for mode in ("cross", "zip"):
            batch = dict(
                year=[2024, 2025], state=state, w2_income=[50_000, 75_000], mode=mode
            )
            _require(
                evaluate_returns(**batch).equals(
                    evaluate_returns(**batch, backend=choice)
                ),
                f"default {mode} batch differs from backend={choice!r}",
            )
    return f"default route: omitted backend matches {choice!r} for scalar, batch and get_backend"


def _graph_only_routes(year: int) -> dict[str, Callable[[str], object]]:
    """Every public way into OTS for a year, each called with an ``on_error`` policy."""
    import tenforty
    from tenforty.backends import OTSBackend, get_backend
    from tenforty.core import evaluate_form, evaluate_natural_input_form
    from tenforty.models import FederalYear, OTSState, OTSYear, TaxReturnInput

    return {
        f"backend='ots' {year}": lambda on_error: tenforty.evaluate_return(
            year=year, backend="ots", on_error=on_error, **SMOKE_RETURN
        ),
        f"backend='ots' {year} batch": lambda on_error: tenforty.evaluate_returns(
            year=[2023, year],
            w2_income=[75_000.0, 75_000.0],
            backend="ots",
            on_error=on_error,
        ),
        f"get_backend('ots', {year})": lambda on_error: get_backend("ots", year),
        f"OTSBackend().evaluate {year}": lambda on_error: OTSBackend().evaluate(
            TaxReturnInput(year=year, **SMOKE_RETURN)
        ),
        f"evaluate_form {year}": lambda on_error: evaluate_form(
            year=year, federal_form_values={"L1a": 75_000}, on_error=on_error
        ),
        f"evaluate_natural_input_form {year}": lambda on_error: (
            evaluate_natural_input_form(
                FederalYear(year) if year == 2026 else OTSYear(year),
                OTSState.NONE,
                {"w2_income": 75_000.0},
                on_error=on_error,
            )
        ),
    }


def _check_graph_only_years_refused(allow_source_tree: bool) -> list[str]:
    """Check that every install refuses OTS for the graph-only years, typed.

    An installed artifact must also ship no OTS module for those years; a
    development checkout builds one for its tests, so only an installed
    artifact is held to that.
    """
    import tenforty
    from tenforty import UnsupportedReturnError

    if not allow_source_tree:
        package = Path(tenforty.__file__).parent
        shipped = sorted(path.name for path in package.glob("otslib_from*"))
        _require(not shipped, f"the install ships test-only OTS files: {shipped}")
        _require(
            importlib.util.find_spec("tenforty.otslib_from2024") is None,
            "the install still finds tenforty.otslib_from2024",
        )
    refused = []
    for year in GRAPH_ONLY_YEARS:
        for name, route in _graph_only_routes(year).items():
            for on_error in ON_ERROR_POLICIES:
                try:
                    route(on_error)
                except UnsupportedReturnError as error:
                    _require(
                        error.code == GRAPH_ONLY_YEAR_CODE,
                        f"{name} (on_error={on_error!r}) refused with code "
                        f"{error.code!r}, not {GRAPH_ONLY_YEAR_CODE!r}: {error}",
                    )
                    continue
                except Exception as error:
                    raise SmokeFailure(
                        f"{name} (on_error={on_error!r}) raised {error!r}, "
                        "not UnsupportedReturnError"
                    ) from error
                raise SmokeFailure(f"{name} (on_error={on_error!r}) computed")
            refused.append(name)
    return refused


def _refusals() -> dict[str, Callable[[str], object]]:
    """Every way into OTS for a year it computes, each called with an ``on_error``."""
    import tenforty
    from tenforty.backends import get_backend
    from tenforty.core import evaluate_form

    return {
        "auto 2023": lambda on_error: tenforty.evaluate_return(
            year=2023, on_error=on_error, **SMOKE_RETURN
        ),
        "backend='ots' 2023": lambda on_error: tenforty.evaluate_return(
            year=2023, backend="ots", on_error=on_error, **SMOKE_RETURN
        ),
        "mixed-year batch": lambda on_error: tenforty.evaluate_returns(
            year=[2023, 2025], w2_income=[75_000.0, 75_000.0], on_error=on_error
        ),
        "evaluate_form": lambda on_error: evaluate_form(
            year=2023, federal_form_values={"L1a": 75_000}, on_error=on_error
        ),
        "get_backend('ots', 2023)": lambda on_error: get_backend("ots", 2023),
    }


def _check_ots_refused(allow_source_tree: bool) -> list[str]:
    """Check that this install ships no OTS module and refuses every OTS route, typed.

    A source tree always has the otslib sources, so only an installed artifact
    is held to shipping none.
    """
    from tenforty import BackendUnavailableError

    if not allow_source_tree:
        import tenforty

        shipped = sorted(
            path.name for path in Path(tenforty.__file__).parent.glob("otslib*")
        )
        _require(not shipped, f"a graph-only install ships OTS files: {shipped}")
        from tenforty._ots_modules import OTS_MODULE_YEARS

        for module in OTS_MODULE_YEARS:
            _require(
                importlib.util.find_spec(module) is None,
                f"a graph-only install still finds {module}",
            )
    refused = []
    for name, route in _refusals().items():
        for on_error in ON_ERROR_POLICIES:
            try:
                route(on_error)
            except BackendUnavailableError:
                continue
            except Exception as error:
                raise SmokeFailure(
                    f"{name} (on_error={on_error!r}) raised {error!r}, "
                    "not BackendUnavailableError"
                ) from error
            raise SmokeFailure(f"{name} (on_error={on_error!r}) did not refuse")
        refused.append(name)
    return refused


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument(
        "--allow-source-tree",
        action="store_true",
        help="skip the installed-location check (for testing this script)",
    )
    parser.add_argument(
        "--expect-backends",
        choices=sorted(EXPECTED_BACKENDS),
        default="ots,graph",
        help="the backends this artifact must ship; 'graph' for a graph-only "
        "build, such as every Windows wheel",
    )
    args = parser.parse_args(argv)
    expected = EXPECTED_BACKENDS[args.expect_backends]

    from tenforty.backends import available_backends

    _check_installed_location(args.allow_source_tree)
    _check_guides()
    available = set(available_backends())
    _require(
        available == expected,
        f"installed backends {sorted(available)}, expected {sorted(expected)}",
    )

    _check_development_isolation()
    checked = [
        name
        for backend in ("graph", "ots")
        if backend in expected
        for name in _check_backend(backend)
    ]
    print(f"evaluated {len(checked)} returns: {', '.join(checked)}")
    print(_check_auto_route(expected))
    print(_check_default_route(expected))
    refused = _check_graph_only_years_refused(args.allow_source_tree)
    print(
        f"refused graph-only years on OTS, typed, under every on_error: {', '.join(refused)}"
    )
    if "ots" not in expected:
        print(
            f"refused OTS, typed, under every on_error: {', '.join(_check_ots_refused(args.allow_source_tree))}"
        )
    return 0


if __name__ == "__main__":
    sys.exit(main())

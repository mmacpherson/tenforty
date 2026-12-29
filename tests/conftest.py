"""Pytest configuration and hypothesis profiles for tenforty tests.

See tests/fixtures/scenarios.py for test data definitions.
"""

import os

import pytest
from hypothesis import HealthCheck, settings

from .fixtures.helpers import graph_backend_available

_graph_passes = 0
_graph_skips = 0
_unexpected_skips: list[str] = []
_require_graph = False

_ALLOWED_GRAPH_LANE_SKIPS = {
    "private directional JSONL endpoint is not enabled": "tests/exact_directional_oracle_test.py",
    "private solver JSONL endpoint is not enabled": "tests/exact_solver_oracle_test.py",
    "set TENFORTY_RUN_EXACT_ORACLE=1 to run the internal Rust JSONL test endpoint": "tests/exact_fraction_oracle_test.py",
    "taxcalc adapter tests require the taxcalc dependency group; set TENFORTY_TAXCALC=1 to run": "tests/taxcalc/adapter_conformance_test.py",
    "taxcalc differential suite is slow; set TENFORTY_TAXCALC=1 to run": "tests/taxcalc/taxcalc_differential_test.py",
    "live TaxCalc version is checked only under the oracle gate": "tests/taxcalc/goldens_test.py",
    "Graph backend has no 2023 state form specs yet": "tests/parity/backend_parity_test.py",
    "Graph backend is available": "tests/unified_api_test.py",
    "builds the vendored OTS programs with a POSIX toolchain; tenforty never builds OTS on Windows": "tests/ots_patch_behavior_test.py",
    "the scope job runs on Linux": "tests/ci_scope_test.py",
    "no C++ compiler to build the generated restore code": "tests/ots_file_scope_state_test.py",
    "no nm to read the extension's symbol table": "tests/ots_file_scope_state_test.py",
    "nm lists no OTS object in the extension's symbol table": "tests/ots_file_scope_state_test.py",
}


_INACTIVE_QA_SKIP_FLAGS = {
    (
        "tests/ms_exact_private_evidence_test.py",
        "private exact JSONL endpoint is not enabled",
    ): "TENFORTY_RUN_EXACT_ORACLE",
    (
        "tests/ms_exact_resolved_witness_test.py",
        "private exact JSONL endpoint is not enabled",
    ): "TENFORTY_RUN_EXACT_ORACLE",
}


def pytest_configure(config):
    """Register custom markers."""
    global _graph_passes, _graph_skips, _unexpected_skips, _require_graph
    _graph_passes = 0
    _graph_skips = 0
    _unexpected_skips = []
    _require_graph = config.getoption("--require-graph")
    config.addinivalue_line(
        "markers", "requires_graph: mark test as requiring graph backend extension"
    )
    config.addinivalue_line(
        "markers",
        "requires_ots: mark test as needing the OTS extension; --graph-only "
        "deselects it",
    )
    config.addinivalue_line(
        "markers",
        "without_ots: the test runs without the OTS extension; overrides "
        "requires_ots from a module, a parameter or the backend='ots' convention",
    )
    config.addinivalue_line(
        "markers",
        "requires_ots_reference: the test runs OTS for a year the package does "
        "not ship (tests/fixtures/ots_reference), which only a development "
        "checkout builds; --without-ots-reference deselects it",
    )


def pytest_addoption(parser):
    """Expose the graph-required CI mode."""
    parser.addoption(
        "--require-graph",
        action="store_true",
        help="require graph evaluation and reject unrecognized test skips",
    )
    parser.addoption(
        "--min-graph-passes",
        type=int,
        default=1,
        help="minimum graph-marked passing tests when --require-graph is set",
    )
    parser.addoption(
        "--graph-only",
        action="store_true",
        help="test a graph-only install: deselect requires_ots tests; refused "
        "when the OTS extension is installed",
    )
    parser.addoption(
        "--without-ots-reference",
        action="store_true",
        help="test an installed wheel, which carries no OTS for 2024 on: "
        "deselect requires_ots_reference tests; refused when the tests' OTS "
        "reference is built",
    )


_OTS_PARAMETERS = ("backend", "engine")


def _runs_on_ots(item) -> bool:
    callspec = getattr(item, "callspec", None)
    return callspec is not None and any(
        callspec.params.get(name) == "ots" for name in _OTS_PARAMETERS
    )


def needs_ots(item) -> bool:
    """Whether this collected test needs the OTS extension to run."""
    return bool(
        item.get_closest_marker("requires_ots")
        and not item.get_closest_marker("without_ots")
    )


def _names_reference_year(value) -> bool:
    from .fixtures.ots_reference import REFERENCE_ONLY_YEARS

    value = getattr(value, "value", value)
    if isinstance(value, bool):
        return False
    if isinstance(value, int):
        return value in REFERENCE_ONLY_YEARS
    if isinstance(value, tuple | list):
        return any(map(_names_reference_year, value))
    if isinstance(value, dict):
        return _names_reference_year(value.get("year"))
    return False


def _reference_year_case(item) -> bool:
    callspec = getattr(item, "callspec", None)
    return callspec is not None and any(
        map(_names_reference_year, callspec.params.values())
    )


def _is_ots_case(item) -> bool:
    callspec = getattr(item, "callspec", None)
    chooses_backend = callspec is not None and any(
        name in callspec.params for name in _OTS_PARAMETERS
    )
    return needs_ots(item) or not chooses_backend


def needs_ots_reference(item) -> bool:
    """Whether this collected test runs OTS for a year the package does not ship.

    Decided per test and per parametrized case, never per module:

    - an OTS case parametrized with a reference year (a ``year`` value, or a
      tuple or row holding one) needs the reference;
    - a test or case marked ``requires_ots_reference`` needs it in its OTS
      cases, for a reference year chosen inside the test. A test that takes no
      ``backend``/``engine`` parameter is wholly an OTS case; in one that does,
      the graph and auto cases run on an installed wheel.

    A test that reaches the reference only for shipped years, or only for
    refusals made before any native call, runs against an installed wheel.
    """
    if item.get_closest_marker("requires_ots_reference") and _is_ots_case(item):
        return True
    return needs_ots(item) and _reference_year_case(item)


def pytest_collection_modifyitems(config, items):
    """Mark OTS-parametrized cases; deselect, not skip, OTS tests an install lacks.

    A case parametrized with ``backend="ots"`` or ``engine="ots"`` is
    ``requires_ots`` by convention; anything else that needs OTS carries the
    marker explicitly. ``without_ots`` overrides both, for a test that takes
    ``backend="ots"`` but is refused or routed before any evaluation. A case
    that runs OTS for a reference year (``needs_ots_reference``) also
    ``requires_ots``; ``--without-ots-reference`` deselects exactly those
    cases, for an installed wheel, and ``--graph-only`` deselects every OTS
    test.

    A deselected test is not a skip, so --require-graph's skip accounting is
    unchanged. The option is refused on an install that has OTS, so the marker
    can never hide a test that could run.
    """
    for item in items:
        if _runs_on_ots(item):
            item.add_marker(pytest.mark.requires_ots)
    reference_cases = [item for item in items if needs_ots_reference(item)]
    for item in reference_cases:
        item.add_marker(pytest.mark.requires_ots)
    if config.getoption("--without-ots-reference"):
        from .fixtures.ots_reference import reference_installed

        if reference_installed():
            raise pytest.UsageError(
                "--without-ots-reference: the tests' OTS reference is built; "
                "run without --without-ots-reference"
            )
        deselected = [
            item
            for item in reference_cases
            if not item.get_closest_marker("without_ots")
        ]
        if deselected:
            config.hook.pytest_deselected(items=deselected)
            items[:] = [item for item in items if item not in deselected]
    if not config.getoption("--graph-only"):
        return
    from tenforty._ots_extension import ots_extension_installed

    if ots_extension_installed():
        raise pytest.UsageError(
            "--graph-only: the OTS extension is installed; run without --graph-only"
        )
    deselected = [item for item in items if needs_ots(item)]
    if deselected:
        config.hook.pytest_deselected(items=deselected)
        items[:] = [item for item in items if not needs_ots(item)]


def pytest_sessionstart(session):
    """Ensure the optional native extension actually evaluates a fresh graph."""
    if not session.config.getoption("--require-graph"):
        return
    if session.config.getoption("--min-graph-passes") < 1:
        raise pytest.UsageError("--min-graph-passes must be positive")

    from tenforty import evaluate_return
    from tenforty.backends import GraphBackend

    if not GraphBackend().is_available():
        raise pytest.UsageError("--require-graph: graph backend is unavailable")

    try:
        for year in GraphBackend.supported_years:
            evaluate_return(year=year, w2_income=100_000, backend="graph")
    except Exception as exc:
        raise pytest.UsageError(
            f"--require-graph: graph backend cannot evaluate: {exc}"
        ) from exc


def pytest_runtest_setup(item):
    """Skip tests marked with requires_graph if graphlib is not available."""
    if any(item.iter_markers(name="requires_graph")):
        if not graph_backend_available():
            if item.config.getoption("--require-graph"):
                pytest.fail("--require-graph: graphlib backend became unavailable")
            pytest.skip("graphlib backend not available (Rust extension not built)")


def pytest_runtest_logreport(report):
    """Track graph-marked passes and skips, including xdist worker reports."""
    global _graph_passes, _graph_skips
    if "requires_graph" in report.keywords:
        if report.when == "call" and report.passed:
            _graph_passes += 1
        elif report.skipped and not hasattr(report, "wasxfail"):
            _graph_skips += 1
    _check_skip_report(report)


def pytest_collectreport(report):
    """Check skipped modules as well as skipped test items."""
    _check_skip_report(report)


def _check_skip_report(report):
    """Reject a skip not explicitly admitted by the graph CI lane."""
    if not _require_graph or not report.skipped or hasattr(report, "wasxfail"):
        return
    detail = (
        report.longrepr[2] if isinstance(report.longrepr, tuple) else report.longrepr
    )
    reason = str(detail).removeprefix("Skipped: ")
    origin = report.nodeid.split("::", 1)[0]
    if _ALLOWED_GRAPH_LANE_SKIPS.get(reason) == origin:
        return
    qa_flag = _INACTIVE_QA_SKIP_FLAGS.get((origin, reason))
    if qa_flag is not None and os.environ.get(qa_flag) != "1":
        return
    _unexpected_skips.append(f"{report.nodeid}: {reason}")


def pytest_sessionfinish(session, exitstatus):
    """Do not let an all-skipped graph suite pass."""
    if session.config.getoption("--require-graph") and not hasattr(
        session.config, "workerinput"
    ):
        minimum = session.config.getoption("--min-graph-passes")
        if exitstatus == pytest.ExitCode.OK and (
            _graph_passes < minimum or _graph_skips or _unexpected_skips
        ):
            session.exitstatus = pytest.ExitCode.TESTS_FAILED
            reporter = session.config.pluginmanager.get_plugin("terminalreporter")
            if reporter is not None:
                reporter.write_line(
                    f"--require-graph: graph-marked passed={_graph_passes}, "
                    f"skipped={_graph_skips}, minimum={minimum}"
                )
                for skipped in _unexpected_skips:
                    reporter.write_line(f"--require-graph: unexpected skip: {skipped}")


@pytest.fixture
def held_out_ots_witness(monkeypatch):
    """Hold the out-of-scope OTS witness state out of graph scope.

    Every OTS-served 2024-2025 state is in graph scope, so tests of routing an
    out-of-scope OTS state hold one out (tests/fixtures/helpers.py).
    """
    from .fixtures.helpers import hold_out_ots_witness

    hold_out_ots_witness(monkeypatch)


@pytest.fixture
def graph_only_install(monkeypatch):
    """Make this install behave as a graph-only one: no OTS extension.

    Runs on any install, so the graph-only contract is tested in every lane,
    not only where the extension is really absent.
    """
    from tenforty import _ots_extension

    monkeypatch.setattr(_ots_extension, "ots_extension_installed", lambda: False)


# No profile sets a wall-clock deadline (tenforty-up2k). A deadline is not a tax
# assertion: under a shared, loaded machine it fails parity and solver oracles
# on timing alone. Every profile states deadline=None once, here, so no test
# needs to; tests/hypothesis_profiles_test.py keeps it that way.
settings.register_profile(
    "ci",
    max_examples=500,
    deadline=None,
    suppress_health_check=[HealthCheck.too_slow],
)
settings.register_profile(
    "dev",
    max_examples=50,
    deadline=None,
    suppress_health_check=[HealthCheck.too_slow],
)
# Ad-hoc deep sweep: `uv run pytest --hypothesis-profile=deep`. Reaches rare
# corners the 500-example ci profile clears only ~40% of the time (bugs with a
# per-example hit rate in ~[1e-4, 2e-3] — obscure-threshold conjunctions). Only
# tests that do NOT pin their own @settings(max_examples=...) inherit this; a
# property meant for the deep sweep should leave max_examples to the profile.
settings.register_profile(
    "deep",
    max_examples=10_000,
    deadline=None,
    suppress_health_check=[HealthCheck.too_slow],
)
# Ad-hoc soak: `uv run pytest --hypothesis-profile=soak`. Deep is a coin flip on
# the rarest defects rather than a net: the float-boundary drop in
# `derived_chain_factor` had a per-example hit rate near 2e-5, which deep clears about
# one run in five — it was found by luck, not by budget. A hundred thousand examples
# turns that into a near-certainty.
#
# Reach for this the way you reach for deep — deliberately, on an engine change, when
# the change is large enough that a one-in-five detection rate is not reassurance.
# Nothing schedules it and nothing gates on it; a targeted strategy that lands ON the
# corner (see `_BINADE_EDGE` in graph_autodiff_properties_test.py) beats buying the
# same corner with reps by four orders of magnitude, so prefer writing one of those
# when the corner is known. This is for the corners nobody has characterized yet.
settings.register_profile(
    "soak",
    max_examples=100_000,
    deadline=None,
    suppress_health_check=[HealthCheck.too_slow],
)
settings.load_profile("dev")  # Default for local dev

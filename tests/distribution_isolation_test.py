"""Run the release boundary tests against installed wheels and editable builds."""

import importlib.util
import zipfile
from pathlib import Path

import pytest
from pydantic import ValidationError

import tenforty as tf
from scripts.check_form_archives import check_archive, check_payloads
from scripts.forms_sync import SPEC, released_files
from tenforty import core, form_manifest, routing
from tenforty.backends import get_backend
from tenforty.backends.graph import GraphBackend
from tenforty.backends.ots import OTSBackend
from tenforty.graph_scope import GRAPH_SCOPE_YEARS
from tenforty.models import OTSState

DEVELOPMENT = Path(__file__).resolve().parents[1] / "tenforty-spec/development"
GRAPH = DEVELOPMENT / "us_tax_graph_2026.json"


@pytest.mark.parametrize("year", [2026, "2026", 2026.0])
@pytest.mark.parametrize("backend", ["auto", "graph", "ots"])
def test_return_year_is_closed(year, backend):
    """Scalar validation and batch dispatch report the unavailable year."""
    with pytest.raises(ValidationError, match="2026") as exc:
        tf.evaluate_return(year=year, backend=backend, allow_unvalidated=True)
    assert exc.value.errors()[0]["loc"] == ("year",)
    supported = 2023 if backend == "ots" else 2025
    for years in (year, [supported, year], [year, supported]):
        with pytest.raises(tf.UnsupportedReturnError, match="2026"):
            tf.evaluate_returns(year=years, backend=backend, allow_unvalidated=True)


@pytest.mark.parametrize("year", [2026, "2026", 2026.0])
@pytest.mark.parametrize(
    "operation", [tf.marginal_rate, tf.marginal_rates, tf.solve_for_income]
)
def test_analysis_year_is_closed(operation, year):
    """An opt-in to unvalidated states cannot activate an unreleased tax year."""
    args = {"target_tax": 1} if operation is tf.solve_for_income else {}
    with pytest.raises(ValidationError, match="2026") as exc:
        operation(year=year, state="CA", allow_unvalidated=True, **args)
    assert exc.value.errors()[0]["loc"] == ("year",)


@pytest.mark.parametrize("backend", ["auto", "graph", "ots"])
@pytest.mark.parametrize("state", [None, "CA"])
def test_dispatch_and_guides(backend, state):
    """Selection, including direct backend requests, refuses before loading."""
    for select in (get_backend, routing.select_backend):
        with pytest.raises(tf.UnsupportedReturnError, match="2026"):
            select(backend, 2026, state, allow_unvalidated=True)
    with pytest.raises(tf.UnsupportedReturnError, match="2026"):
        tf.guide(year=2026, state=state)


@pytest.mark.parametrize("policy", ["raise", "warn", "ignore"])
def test_batch_policy_cannot_suppress_an_unavailable_year(policy):
    """The batch error policy applies only to supported routes."""
    with pytest.raises(tf.UnsupportedReturnError, match="2026"):
        tf.evaluate_returns(year=[2025, 2026], mode="zip", on_error=policy)


def test_discovery_has_no_2026():
    """Queries for inventories and availability use absence as their signal."""
    for inventory in (
        routing.GRAPH_YEARS,
        routing.AUTO_GRAPH_YEARS,
        routing.OTS_YEARS,
        GRAPH_SCOPE_YEARS,
        GraphBackend.supported_years,
        OTSBackend.supported_years,
        form_manifest.manifest_years(),
    ):
        assert 2026 not in inventory
    for state in (None, *OTSState):
        assert not routing.graph_covers(2026, state)
        assert not routing.ots_covers(2026, state)
        assert not routing.ots_serves(2026, state)
    assert form_manifest.manifest_for(2026) is None
    assert not form_manifest.by_jurisdiction(2026)
    assert not form_manifest.concept_fields(2026)
    assert tf.state_facts.social_security_wage_base(2026) is None
    with pytest.raises(ValidationError, match="2026"):
        tf.state_facts.available("MS", 2026)
    for year in ("2026", 2026.0):
        with pytest.raises(ValueError, match=r"integer year.*2026"):
            tf.guide(year=year)
    assert importlib.util.find_spec("tenforty.__main__") is None


@pytest.mark.requires_ots
def test_raw_ots_year():
    """An installed OTS backend has no raw 2026 form."""
    with pytest.raises(ValueError, match=r"No form available.*2026"):
        core.evaluate_form(2026)


@pytest.mark.requires_graph
def test_private_native_inventory():
    """Keep the engine diagnostics off the public namespaces."""
    from tenforty import graphlib
    from tenforty.graphlib import _graphlib

    names = {"_planning_rate", "_planning_rates", "_decision_trace", "_solve_2026"}
    assert names <= set(dir(_graphlib._ExactRuntime))
    assert names.intersection(dir(graphlib.Runtime)) == {"_decision_trace"}
    for public in (tf, graphlib, graphlib.ResolvedRuntime, _graphlib):
        assert names.isdisjoint(dir(public))
        assert {name.removeprefix("_") for name in names}.isdisjoint(dir(public))


@pytest.mark.requires_graph
def test_development_pair_is_not_a_packaged_year(monkeypatch, tmp_path):
    """Try real assets as a directory, path, environment override and year alias."""
    from tenforty.graphlib import FilingStatus, Graph, ResolvedRuntime

    monkeypatch.chdir(DEVELOPMENT)
    for key, path in (
        ("TENFORTY_FORMS_DIR", DEVELOPMENT),
        ("TENFORTY_GRAPH_PATH", GRAPH),
    ):
        monkeypatch.setenv(key, str(path))
    with pytest.raises(ValueError, match="2026 graph/manifest identity"):
        form_manifest.verify_graph_artifact(DEVELOPMENT, 2026)
    for year in (2026, "2026", str(GRAPH)):
        with pytest.raises(ValueError, match="2026"):
            ResolvedRuntime(year, FilingStatus.single)
        with pytest.raises(ValidationError, match="year"):
            tf.evaluate_return(year=year, backend="graph")
    for suffix in (".json", ".manifest.json"):
        (tmp_path / f"us_tax_graph_2025{suffix}").write_bytes(
            (DEVELOPMENT / f"us_tax_graph_2026{suffix}").read_bytes()
        )
    with pytest.raises(ValueError, match="2025 graph/manifest identity"):
        form_manifest.verify_graph_artifact(tmp_path, 2025)
    with pytest.raises(ValueError):
        Graph.from_json(str(GRAPH))


@pytest.mark.parametrize(
    "member",
    [
        "tenforty/renamed.json",
        "tenforty/otslib/ots_2024_US_1040.cpp",
        "tenforty/otslib/ots_2025_US_1040_Sched_1_A.pxd",
        "tenforty/otslib/ots_2030_US_1040.pxd",
        "tenforty/otslib_from2024.so",
        "tenforty/tables/2026.bin",
        "tenforty/data/cases.csv",
        "tenforty/fixtures/rows.txt",
        "tenforty/__main__.py",
        "example.dist-info/entry_points.txt",
    ],
)
def test_extra_archive_member(tmp_path, member):
    """Unexpected data or commands fail the same check run on CI artifacts."""
    archive = tmp_path / "example.whl"
    with zipfile.ZipFile(archive, "w") as wheel:
        for name in released_files(SPEC / "generated/released.json"):
            wheel.writestr("tenforty/forms/" + name, b"")
        wheel.writestr(member, b"")
    with pytest.raises(ValueError, match="Unexpected"):
        check_archive(archive)


@pytest.mark.parametrize(
    "payload",
    [
        b"us_schedule_1_FirstBusiness",
        b"_solve_2026",
        b"us_tax_graph_2026",
        b"wages_Claimable",
    ],
)
def test_hidden_development_payload(tmp_path, payload):
    """A renamed file or compiled extension can carry unreleased content."""
    archive = tmp_path / "example.whl"
    with zipfile.ZipFile(archive, "w") as wheel:
        wheel.writestr(
            "tenforty/graphlib/graphlib.so",
            b"_decision_trace _planning_rate _planning_rates _solve_2026 us_schedule_1_FirstBusiness",
        )
    check_payloads(archive)
    with zipfile.ZipFile(archive, "a") as wheel:
        wheel.writestr("tenforty/assets/other.dat", payload)
    with pytest.raises(ValueError, match="Development payload"):
        check_payloads(archive)


@pytest.mark.parametrize("code", "AK FL NV SD TN TX WA WY".split())
def test_state_mapping_does_not_enable_2026(code):
    """The year-independent output mapping alone cannot open a route."""
    from tenforty.graph_scope import graph_state_in_scope
    from tenforty.mappings import STATE_FORM_NAMES, state_output_lines

    state = OTSState(code)
    assert STATE_FORM_NAMES[state] == f"{code.lower()}_notax"
    assert state_output_lines(state, 2026) == {
        "state_total_tax": f"L1_{code.lower()}_tax"
    }
    assert not routing.graph_covers(2026, state)
    assert not graph_state_in_scope(state, 2026)
    with pytest.raises(tf.UnsupportedReturnError, match="2026"):
        routing.select_backend("graph", 2026, state, allow_unvalidated=True)

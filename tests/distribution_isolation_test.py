"""Run the release boundary tests against installed wheels and editable builds."""

import importlib.util
import json
import zipfile
from pathlib import Path

import pytest
from pydantic import ValidationError

import tenforty as tf
from scripts.check_form_archives import FEDERAL_FILES, check_archive, check_payloads
from scripts.forms_sync import SPEC, released_files
from tenforty import core, form_manifest, routing
from tenforty.backends import get_backend
from tenforty.backends.graph import GraphBackend
from tenforty.backends.ots import OTSBackend
from tenforty.graph_scope import GRAPH_SCOPE_YEARS
from tenforty.models import OTSState

DEVELOPMENT = Path(__file__).resolve().parents[1] / "tenforty-spec/development"
GRAPH = DEVELOPMENT / "us_tax_graph_2026.json"


@pytest.mark.parametrize("year", [2027, "2027", 2027.0])
@pytest.mark.parametrize("backend", ["auto", "graph", "ots"])
def test_return_year_is_closed(year, backend):
    """Scalar validation and batch dispatch report the unavailable year."""
    with pytest.raises(ValidationError, match="2027") as exc:
        tf.evaluate_return(year=year, backend=backend, allow_unvalidated=True)
    assert exc.value.errors()[0]["loc"][0] == "year"
    supported = 2023 if backend == "ots" else 2025
    for years in (year, [supported, year], [year, supported]):
        with pytest.raises(tf.UnsupportedReturnError, match="2027"):
            tf.evaluate_returns(year=years, backend=backend, allow_unvalidated=True)


@pytest.mark.parametrize("year", [2027, "2027", 2027.0])
@pytest.mark.parametrize(
    "operation", [tf.marginal_rate, tf.marginal_rates, tf.solve_for_income]
)
def test_analysis_year_is_closed(operation, year):
    """An opt-in to unvalidated states cannot activate an unreleased tax year."""
    args = {"target_tax": 1} if operation is tf.solve_for_income else {}
    with pytest.raises(ValidationError, match="2027") as exc:
        operation(year=year, state="CA", allow_unvalidated=True, **args)
    assert exc.value.errors()[0]["loc"][0] == "year"


@pytest.mark.parametrize("backend", ["auto", "graph", "ots"])
@pytest.mark.parametrize("state", [None, "CA"])
def test_dispatch_and_guides(backend, state):
    """Selection, including direct backend requests, refuses before loading."""
    for select in (get_backend, routing.select_backend):
        with pytest.raises(tf.UnsupportedReturnError, match="2027"):
            select(backend, 2027, state, allow_unvalidated=True)
    with pytest.raises(tf.UnsupportedReturnError, match="2027"):
        tf.guide(year=2027, state=state)


@pytest.mark.parametrize("policy", ["raise", "warn", "ignore"])
def test_batch_policy_cannot_suppress_an_unavailable_year(policy):
    """The batch error policy applies only to supported routes."""
    with pytest.raises(tf.UnsupportedReturnError, match="2027"):
        tf.evaluate_returns(year=[2025, 2027], mode="zip", on_error=policy)


def test_discovery_has_no_2027():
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
        assert 2027 not in inventory
    for state in (None, *OTSState):
        assert not routing.graph_covers(2027, state)
        assert not routing.ots_covers(2027, state)
        assert not routing.ots_serves(2027, state)
    assert form_manifest.manifest_for(2027) is None
    assert not form_manifest.by_jurisdiction(2027)
    assert not form_manifest.concept_fields(2027)
    assert tf.state_facts.social_security_wage_base(2027) is None
    with pytest.raises(ValidationError, match="2027"):
        tf.state_facts.available("MS", 2027)
    for year in ("2027", 2027.0):
        with pytest.raises(ValueError, match=r"integer year.*2027"):
            tf.guide(year=year)
    assert importlib.util.find_spec("tenforty.__main__") is None


@pytest.mark.requires_ots
def test_raw_ots_year():
    """An installed OTS backend has no raw 2026 form."""
    with pytest.raises(tf.UnsupportedReturnError, match="2026") as caught:
        core.evaluate_form(2026)
    assert caught.value.code == "graph_only_year"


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
def test_federal_projection_uses_only_packaged_identity(monkeypatch, tmp_path):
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
        if year == 2026:
            assert (
                tf.evaluate_return(year=year, backend="graph").total_tax
                == tf.evaluate_return(year=year).total_tax
            )
        else:
            with pytest.raises(
                (ValidationError, tf.UnsupportedReturnError), match="year"
            ):
                tf.evaluate_return(year=year, backend="graph")
    for suffix in (".json", ".manifest.json"):
        (tmp_path / f"us_tax_graph_2025{suffix}").write_bytes(
            (DEVELOPMENT / f"us_tax_graph_2026{suffix}").read_bytes()
        )
    with pytest.raises(ValueError, match="2025 graph/manifest identity"):
        form_manifest.verify_graph_artifact(tmp_path, 2025)
    with pytest.raises(ValueError):
        Graph.from_json(str(GRAPH))


def _write_wheel(archive, member):
    with zipfile.ZipFile(archive, "w") as wheel:
        for name in released_files(SPEC / "generated/released.json"):
            wheel.writestr("tenforty/forms/" + name, b"")
        for name in FEDERAL_FILES:
            wheel.writestr("tenforty/federal/" + name, b"")
        wheel.writestr(member, b"")


def test_version_in_wheel_metadata_directory(tmp_path):
    """A distribution version can contain the year of a provisional estimate."""
    archive = tmp_path / "tenforty-2026.1-py3-none-any.whl"
    _write_wheel(archive, "tenforty-2026.1.dist-info/licenses/LICENSE.txt")
    check_archive(archive)


@pytest.mark.parametrize(
    "member",
    [
        "tenforty-2026.1.dist-info/2026.bin",
        "tenforty-2026.2.dist-info/METADATA",
        "other-2026.1.dist-info/METADATA",
        "tenforty/tenforty-2026.1.dist-info/METADATA",
        "tenforty/forms/us_tax_graph_2026.json",
        "tenforty-2026.1.dist-info/entry_points.txt",
        "tenforty-2026.1.dist-info/fixtures/rows.txt",
    ],
)
def test_versioned_wheel_still_rejects_unexpected_files(tmp_path, member):
    """Only the exact metadata root is exempt from the year check."""
    archive = tmp_path / "tenforty-2026.1-py3-none-any.whl"
    _write_wheel(archive, member)
    with pytest.raises(ValueError, match="Unexpected development or CLI file"):
        check_archive(archive)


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
    _write_wheel(archive, member)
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
        wheel.writestr("tenforty/AGENTS_START_HERE.md", b"# Start")
        wheel.writestr(
            "tenforty/graphlib/graphlib.so",
            b"_decision_trace _planning_rate _planning_rates _solve_2026 us_schedule_1_FirstBusiness",
        )
    check_payloads(archive)
    with zipfile.ZipFile(archive, "a") as wheel:
        wheel.writestr("tenforty/assets/other.dat", payload)
    with pytest.raises(ValueError, match="Development payload"):
        check_payloads(archive)


def test_federal_graph_identity():
    """Every embedded table and mapping matches the reviewed compiler output."""
    from tenforty.federal import runtime

    for name in FEDERAL_FILES:
        assert (
            Path(runtime.__file__).with_name(name).read_bytes()
            == (DEVELOPMENT / name).read_bytes()
        )


@pytest.mark.parametrize("backend", ["auto", "graph", "ots"])
def test_federal_scope(backend):
    """Only declared no-income-tax states are available, even with opt-in."""
    for state in OTSState:
        if state is OTSState.NONE:
            continue
        if state.value in "AK FL NV SD TN TX WA WY".split() and backend != "ots":
            assert routing.select_backend(backend, 2026, state) == "graph"
            continue
        assert backend == "ots" or not routing.graph_covers(2026, state)
        with pytest.raises(tf.UnsupportedReturnError, match="2026") as caught:
            routing.select_backend(backend, 2026, state, allow_unvalidated=True)
        assert caught.value.code == (
            "graph_only_year" if backend == "ots" else "state_year_unavailable"
        )
    if backend == "ots":
        with pytest.raises(tf.UnsupportedReturnError, match="2026"):
            tf.evaluate_return(2026, backend=backend)
    else:
        assert routing.select_backend(backend, 2026, None) == "graph"


@pytest.mark.requires_graph
def test_federal_batch_position():
    """Preserve omitted service type and the position of a late refusal."""
    args = dict(
        year=[2025, 2026], mode="zip", w2_income=250000, self_employment_income=30000
    )
    with pytest.raises(tf.UnsupportedReturnError) as error:
        tf.evaluate_returns(**args)
    assert error.value.identifier == "qbi_is_sstb"
    assert error.value.details["row_index"] == 1
    assert tf.evaluate_returns(**args, qbi_is_sstb=False).height == 2
    active = tf.evaluate_returns(
        **(args | dict(w2_income=300000, self_employment_income=5000)),
        qbi_is_sstb=False,
    )
    assert "federal.form_8995.line_16.material_participation" in {
        json.loads(record)["id"] for record in active["assumptions"][1].to_list()
    }


@pytest.mark.requires_graph
def test_backend_matches_public():
    """Both direct and routed calls use the packaged map, including exact gradients."""
    from tenforty.models import TaxReturnInput

    args = dict(
        year=2026,
        w2_income=65550,
        qualified_dividends=465.02,
        long_term_capital_gains=42987.34,
    )
    backend = GraphBackend()
    model = TaxReturnInput(**args)
    result = tf.evaluate_return(**args)
    assert backend.evaluate(model) == result
    assert backend.gradient(model, "total_tax", "w2_income") == tf.marginal_rate(**args)
    assert backend.gradients(model, "total_tax") == tf.marginal_rates(**args)
    columns = {k: [value] for k, value in args.items() if k != "year"}
    assert backend.evaluate_batch(2026, None, columns, ["Single"])["total_tax"] == [
        result.total_tax
    ]


@pytest.mark.parametrize("code", "AK FL NV SD TN TX WA WY".split())
def test_declared_state_mapping_2026(code):
    """The declared state output and public route must agree."""
    from tenforty.graph_scope import graph_state_in_scope
    from tenforty.mappings import STATE_FORM_NAMES, state_output_lines

    state = OTSState(code)
    assert STATE_FORM_NAMES[state] == f"{code.lower()}_notax"
    assert state_output_lines(state, 2026) == {
        "state_total_tax": f"L1_{code.lower()}_tax"
    }
    assert routing.graph_covers(2026, state)
    assert graph_state_in_scope(state, 2026)
    assert routing.select_backend("graph", 2026, state) == "graph"


@pytest.mark.parametrize("operation", [tf.evaluate_return, tf.evaluate_returns])
@pytest.mark.parametrize("policy", ["warn", "raise", "ignore"])
def test_graph_only_precedes_state_limit(operation, policy):
    """The caller must change backend before a state can be considered."""
    facts = dict(
        year=2026, state="CA", w2_income=75000, on_error=policy, allow_unvalidated=True
    )
    with pytest.raises(tf.UnsupportedReturnError) as error:
        operation(backend="ots", **facts)
    assert error.value.code == "graph_only_year"
    with pytest.raises(tf.UnsupportedReturnError) as error:
        operation(backend="graph", **facts)
    assert error.value.code == "state_year_unavailable"

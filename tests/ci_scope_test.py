"""Check which changed paths escalate a pull request's CI coverage."""

import re
from pathlib import Path

import pytest
import yaml


@pytest.fixture(scope="module")
def builds():
    """Read the scope job's build-related pattern from the workflow itself."""
    workflow = yaml.safe_load(
        (Path(__file__).resolve().parents[1] / ".github/workflows/ci.yml").read_text(
            encoding="utf-8"
        )
    )
    script = next(
        step["run"]
        for step in workflow["jobs"]["scope"]["steps"]
        if step.get("id") == "choose"
    )
    (pattern,) = re.findall(r"builds='([^']*)'", script)
    return re.compile(pattern)


@pytest.fixture(scope="module")
def rust():
    """Read the scope job's Rust source pattern from the workflow itself."""
    workflow = yaml.safe_load(
        (Path(__file__).resolve().parents[1] / ".github/workflows/ci.yml").read_text(
            encoding="utf-8"
        )
    )
    script = next(
        step["run"]
        for step in workflow["jobs"]["scope"]["steps"]
        if step.get("id") == "choose"
    )
    (pattern,) = re.findall(r"rust='([^']*)'", script)
    return re.compile(pattern)


@pytest.mark.parametrize(
    "path",
    [
        "src/tenforty/otslib/ots.pyx",
        "src/tenforty/otslib/ots_amalgamation.cpp",
        "ots/amalgamate.py",
        "crates/tenforty-graph/Cargo.toml",
        "crates/tenforty-graph/build.rs",
        "Cargo.lock",
        "setup.py",
        "pyproject.toml",
        "uv.lock",
        "build_commands.py",
        "MANIFEST.in",
        ".github/workflows/ci.yml",
    ],
)
def test_build_inputs_escalate(builds, path):
    """Changes to how a wheel is built get macOS, Windows and packaging."""
    assert builds.search(path)


@pytest.mark.parametrize(
    "path",
    [
        "crates/tenforty-graph/src/eval.rs",
        "crates/tenforty-graph/src/exact_runtime/solver.rs",
        "crates/tenforty-graph/tests/tax_table_quantize.rs",
        "crates/tenforty-graph/benches/eval.rs",
    ],
)
def test_rust_sources_take_the_code_tier(builds, rust, path):
    """Rust source changes get Windows and wheel installs, not macOS."""
    assert not builds.search(path)
    assert rust.search(path)


@pytest.mark.parametrize(
    "path",
    [
        "crates/tenforty-graph/demo/browser_contract.json",
        "src/tenforty/core.py",
        "src/tenforty/forms/us_tax_graph_2025.json",
        "tenforty-spec/forms/US1040_2025.hs",
        "tests/core_test.py",
        "docs/state-facts.md",
    ],
)
def test_other_changes_stay_routine(builds, rust, path):
    """Ordinary code, data and docs changes keep the routine tier."""
    assert not builds.search(path)
    assert not rust.search(path)


def test_no_pull_request_tier_runs_macos():
    """MacOS runs only on main, the schedule, dispatches and release."""
    workflow = yaml.safe_load(
        (Path(__file__).resolve().parents[1] / ".github/workflows/ci.yml").read_text(
            encoding="utf-8"
        )
    )
    script = next(
        step["run"]
        for step in workflow["jobs"]["scope"]["steps"]
        if step.get("id") == "choose"
    )
    pull_request_tiers = script.split("escalated)", 1)[1].split("esac", 1)[0]
    assert "macos" not in pull_request_tiers


def _scope_run():
    workflow = yaml.safe_load(
        (Path(__file__).resolve().parents[1] / ".github/workflows/ci.yml").read_text(
            encoding="utf-8"
        )
    )
    return workflow, next(
        step["run"]
        for step in workflow["jobs"]["scope"]["steps"]
        if step.get("id") == "choose"
    )


def test_main_pushes_skip_macos_but_release_runs_keep_it():
    """MacOS waits for dispatches, the schedule and release.yml."""
    workflow, script = _scope_run()
    (rule,) = re.findall(r"if \[ \"\$EVENT\" = pull_request \] \|\|[^\n]*", script)
    assert '"$EVENT" = push' in rule
    assert '"$REF" = refs/heads/main' in rule
    assert "macos=false" in script.split(rule, 1)[1].split("fi", 1)[0]
    excluded = {
        row["os"]
        for row in workflow["jobs"]["build-wheels"]["strategy"]["matrix"]["exclude"]
    }
    assert all("needs.scope.outputs.macos == 'false'" in os for os in excluded)
    assert any("'macos-latest'" in os for os in excluded)
    assert any("'macos-15-intel'" in os for os in excluded)

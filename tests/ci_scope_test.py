"""Check which changed paths escalate a pull request's CI coverage."""

import json
import os
import re
import subprocess
import sys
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
        "src/tenforty/otslib_from2024/ots.pyx",
        "src/tenforty/otslib_from2024/ots_amalgamation_from2024.cpp",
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
    """Changes to how a wheel is built get Windows and packaging checks."""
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


def _choose_coverage(tmp_path, event, ref):
    """Run the scope job's own script and read back the outputs it writes."""
    _, script = _scope_run()
    output = tmp_path / "github_output"
    subprocess.run(
        ["bash", "-e", "-o", "pipefail", "-c", script],
        env={
            "PATH": os.environ["PATH"],
            "EVENT": event,
            "REF": ref,
            "GITHUB_OUTPUT": str(output),
        },
        check=True,
        capture_output=True,
    )
    return dict(
        line.split("=", 1) for line in output.read_text(encoding="utf-8").splitlines()
    )


@pytest.mark.skipif(sys.platform == "win32", reason="the scope job runs on Linux")
@pytest.mark.parametrize(
    ("event", "ref", "macos", "validate_macos"),
    [
        ("push", "refs/heads/main", False, False),
        ("push", "refs/tags/v2026.1", True, False),
        ("schedule", "refs/heads/main", True, True),
        ("workflow_dispatch", "refs/heads/main", True, True),
        ("workflow_dispatch", "refs/tags/v2026.1", True, True),
    ],
)
def test_full_tier_coverage(tmp_path, event, ref, macos, validate_macos):
    """Release tags keep both Mac wheel jobs and reuse preflight validation."""
    outputs = _choose_coverage(tmp_path, event, ref)
    assert outputs["tier"] == "full"
    wheels = json.loads(outputs["build-wheels"])
    mac_runners = {"macos-latest", "macos-15-intel"} if macos else set()
    expected = {"ubuntu-latest", "ubuntu-24.04-arm", "windows-latest"} | mac_runners
    assert {row["os"] for row in wheels} == expected
    for runner in expected:
        builds = " ".join(row["build"] for row in wheels if row["os"] == runner)
        assert builds.split() == [f"cp3{minor}-*" for minor in range(10, 16)]
    assert all("macos_target" in row for row in wheels if row["os"] in mac_runners)
    assert {row["os"] for row in json.loads(outputs["wheel-install"])} == expected
    versions = [f"3.{minor}" for minor in range(10, 16)]
    expected_versions = {"ubuntu-latest": versions, "windows-latest": ["3.10", "3.15"]}
    if validate_macos:
        expected_versions["macos-latest"] = versions
    assert sorted(
        (row["os"], row["python-version"]) for row in json.loads(outputs["validate"])
    ) == sorted(
        (runner, version)
        for runner, pythons in expected_versions.items()
        for version in pythons
    )


def test_no_matrix_excludes_without_a_vector():
    """GitHub rejects a matrix whose exclude keys name no vector, with no job run."""
    workflow, _ = _scope_run()
    for name, job in workflow["jobs"].items():
        matrix = job.get("strategy", {}).get("matrix", {})
        for row in matrix.get("exclude", []):
            assert set(row) <= set(matrix) - {"include", "exclude"}, name

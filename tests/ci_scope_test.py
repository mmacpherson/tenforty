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


@pytest.mark.parametrize(
    "path",
    [
        "src/tenforty/otslib/ots.pyx",
        "src/tenforty/otslib/ots_amalgamation.cpp",
        "ots/amalgamate.py",
        "crates/tenforty-graph/src/eval.rs",
        "crates/tenforty-graph/Cargo.toml",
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
    """Changes to what a wheel is built from get macOS, Windows and packaging."""
    assert builds.search(path)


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
def test_other_changes_stay_routine(builds, path):
    """Ordinary code, data and docs changes keep the routine tier."""
    assert not builds.search(path)

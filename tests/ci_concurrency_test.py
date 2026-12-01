"""Evaluate the workflow's concurrency expressions across event contexts."""

import re
import shlex
from pathlib import Path
from types import SimpleNamespace

import pytest
import yaml


@pytest.fixture
def workflow():
    """Load the actual workflow policy without mirroring its expressions."""
    return yaml.safe_load(
        (Path(__file__).resolve().parents[1] / ".github/workflows/ci.yml").read_text(
            encoding="utf-8"
        )
    )


def test_workflow_name_starts_the_concurrency_group(workflow):
    """Prefix the concurrency group with this workflow's name."""
    assert workflow["name"] == "ci"


def _expression(source, context, runner=None):
    """Translate the string/boolean expression subset used by this policy."""
    source = source.replace("&&", " and ").replace("||", " or ")
    source = re.sub(r"!(?!=)", " not ", source)
    return eval(
        source.strip(),
        {
            "__builtins__": {},
            "github": context,
            "runner": runner,
            "startsWith": str.startswith,
        },
    )


def _policy(workflow, event, ref, run_id, caller="ci"):
    context = SimpleNamespace(
        workflow=caller, event_name=event, ref=ref, run_id=str(run_id)
    )
    policy = workflow["concurrency"]
    group = re.sub(
        r"\$\{\{(.*?)\}\}",
        lambda match: str(_expression(match.group(1), context)),
        policy["group"],
        flags=re.DOTALL,
    )
    cancel = _expression(policy["cancel-in-progress"][3:-2], context)
    return group, cancel


@pytest.mark.parametrize(
    ("event", "ref", "caller", "shared", "cancel"),
    [
        ("pull_request", "refs/pull/7/merge", "ci", "refs/pull/7/merge", True),
        ("push", "refs/heads/main", "ci", "main", False),
        ("push", "refs/tags/v2025.15", "release", None, False),
        ("schedule", "refs/heads/main", "ci", None, False),
        ("workflow_dispatch", "refs/heads/feature", "ci", None, False),
        ("workflow_dispatch", "refs/heads/main", "ci", None, False),
    ],
)
def test_event_policy(workflow, event, ref, caller, shared, cancel):
    """A PR's pushes cancel; main's pushes queue in one group; others never wait."""
    first, cancels = _policy(workflow, event, ref, 101, caller)
    second, _ = _policy(workflow, event, ref, 102, caller)
    assert cancels is cancel
    assert (first == second) is (shared is not None)
    assert first == f"{caller}-{shared or '101'}"


def test_different_pull_requests_do_not_cancel_each_other(workflow):
    """Each pull request has a group of its own."""
    first, _ = _policy(workflow, "pull_request", "refs/pull/7/merge", 101)
    second, _ = _policy(workflow, "pull_request", "refs/pull/8/merge", 102)
    assert first != second


@pytest.mark.parametrize(
    ("first_event", "first_ref", "second_event", "second_ref"),
    [
        (
            "workflow_dispatch",
            "refs/heads/feature",
            "pull_request",
            "refs/pull/7/merge",
        ),
        (
            "pull_request",
            "refs/pull/7/merge",
            "workflow_dispatch",
            "refs/heads/feature",
        ),
        (
            "workflow_dispatch",
            "refs/heads/feature",
            "workflow_dispatch",
            "refs/heads/feature",
        ),
        ("push", "refs/tags/v2025.15", "push", "refs/tags/v2025.15"),
        ("push", "refs/heads/main", "schedule", "refs/heads/main"),
        ("push", "refs/heads/main", "workflow_dispatch", "refs/heads/main"),
    ],
)
def test_dispatch_and_release_runs_are_never_replaced(
    workflow, first_event, first_ref, second_event, second_ref
):
    """Protect explicit full runs and release calls from any other run."""
    first, _ = _policy(workflow, first_event, first_ref, 101)
    second, _ = _policy(workflow, second_event, second_ref, 102)
    assert first != second


@pytest.mark.parametrize("runner_os", ["Linux", "macOS", "Windows"])
def test_validate_keeps_windows_serial_and_other_platforms_parallel(
    workflow, runner_os
):
    """Preserve Windows graph-only flags while Linux/macOS use work stealing."""
    command = next(
        step["run"]
        for step in workflow["jobs"]["validate"]["steps"]
        if step.get("name") == "Run tests"
    )
    command = command.replace(
        "${{ matrix.pytest-args }}", "--graph-only" if runner_os == "Windows" else ""
    )
    command = re.sub(
        r"\$\{\{(.*?)\}\}",
        lambda match: str(
            _expression(match.group(1), None, SimpleNamespace(os=runner_os))
        ),
        command,
        flags=re.DOTALL,
    )
    arguments = shlex.split(command)
    assert ("--graph-only" in arguments) is (runner_os == "Windows")
    assert ("-n" in arguments) is (runner_os != "Windows")
    assert ("--dist" in arguments) is (runner_os != "Windows")
    if runner_os != "Windows":
        assert arguments[arguments.index("-n") + 1] == "auto"
        assert arguments[arguments.index("--dist") + 1] == "worksteal"
    assert "--require-graph" in arguments
    assert "--min-graph-passes=200" in arguments

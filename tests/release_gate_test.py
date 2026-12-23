"""Check that a release tag requires the pre-tag full-matrix check."""

from pathlib import Path

import yaml


def _release():
    return yaml.safe_load(
        (
            Path(__file__).resolve().parents[1] / ".github/workflows/release.yml"
        ).read_text(encoding="utf-8")
    )


def test_tag_check_requires_a_passing_dispatch_run_at_the_tagged_commit():
    """Publishing waits for check-tag, which needs make release-check's run."""
    workflow = _release()
    job = workflow["jobs"]["check-tag"]
    assert job["permissions"]["actions"] == "read"
    (step,) = [
        step
        for step in job["steps"]
        if step.get("name") == "Require a passing pre-tag check on this commit"
    ]
    query = step["run"]
    assert "actions/workflows/ci.yml/runs" in query
    assert "event=workflow_dispatch" in query
    assert "head_sha=$GITHUB_SHA" in query
    assert "status=success" in query
    assert workflow["jobs"]["ci"]["needs"] == "check-tag"
    assert workflow["jobs"]["ci"]["uses"] == "./.github/workflows/ci.yml"
    assert workflow["jobs"]["publish"]["needs"] == "ci"

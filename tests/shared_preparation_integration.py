"""Live Python graph vs packed Node comparison for tenforty-6j67.1.

Needs a staged ``bindings/wasm/js/dist``, so the module name is outside
pytest's default file patterns and the default suite does not collect it. The
lane that stages the npm package runs it by explicit path, where a missing
prerequisite is a failure::

    pytest tests/shared_preparation_integration.py --require-graph
"""

from __future__ import annotations

from copy import deepcopy
from pathlib import Path

import pytest

from tenforty.graph_scope import NO_INCOME_TAX_STATES
from tenforty.state_facts import FEDERAL_MEDICARE_WAGES_ID

from .shared_preparation_baseline_test import (
    ROOT,
    ComparatorError,
    build_case_matrix,
    collect_artifact_hashes,
    compare_coverage,
    compare_runs,
    installed_python_forms_dir,
    node_and_npm_available,
    pack_and_install_node_consumer,
    query_node_coverage,
    run_node_cases,
    run_python_cases,
)


def test_unstaged_package_fails_instead_of_skipping(tmp_path: Path) -> None:
    """A worktree with no staged dist is an error, never a skip."""
    assert not node_and_npm_available(tmp_path)
    with pytest.raises(ComparatorError, match="Staged npm package not found"):
        pack_and_install_node_consumer(tmp_path, tmp_path / "consumer")


@pytest.mark.requires_graph
def test_live_python_vs_packed_node_baseline(tmp_path: Path) -> None:
    """Compare installed Python graph against offline-installed packed Node build."""
    assert node_and_npm_available(ROOT), (
        "node, npm and a staged bindings/wasm/js/dist are required; "
        "run `npm run stage` in bindings/wasm/js first"
    )

    consumer_dir = tmp_path / "consumer"
    installed_pkg, _pack_meta = pack_and_install_node_consumer(ROOT, consumer_dir)
    py_hashes = collect_artifact_hashes(installed_python_forms_dir())
    js_hashes = collect_artifact_hashes(installed_pkg / "dist" / "forms")

    node_coverage = query_node_coverage(consumer_dir)
    coverage = compare_coverage(node_coverage)
    assert coverage["node_only_combinations"] == 0
    assert coverage["intersection_combinations"] > 200

    cases = build_case_matrix(node_coverage)
    py_rows = run_python_cases(cases)
    js_rows = run_node_cases(consumer_dir, cases)

    report = compare_runs(cases, py_rows, js_rows, py_hashes, js_hashes)
    assert report["counts"]["total_cases"] == len(cases)
    assert report["counts"]["outcome_mismatches"] == 0, report["outcome_mismatches"][:5]
    assert report["counts"]["numeric_mismatches"] == 0, report["numeric_mismatches"][:5]
    assert report["counts"]["rate_mismatches"] == 0, report["rate_mismatches"][:5]

    # Known baseline gaps remain visible (never masked) and bounded to expected scope.
    assert report["counts"]["assumption_mismatches"] > 0
    assert report["counts"]["zero_vs_null_diffs"] > 0
    zero_null_jurisdictions = {d["jurisdiction"] for d in report["zero_vs_null_diffs"]}
    assert zero_null_jurisdictions <= ({"US"} | {s.value for s in NO_INCOME_TAX_STATES})

    # Non-vacuous live disclosure-loss mutation on cov_2025_NY_single_90k:
    # FEDERAL_MEDICARE_WAGES_ID is shared before mutation; removing only it must
    # surface it in python_only while preserving all pre-mutation NY differences.
    pre_ny = next(
        m
        for m in report["assumption_mismatches"]
        if m["case_id"] == "cov_2025_NY_single_90k"
    )
    assert FEDERAL_MEDICARE_WAGES_ID not in pre_ny["python_only"]
    assert FEDERAL_MEDICARE_WAGES_ID not in pre_ny["node_only"]
    assert "ny.it201.city_resident_tax_not_included" in pre_ny["python_only"]

    mutated_js = deepcopy(js_rows)
    ny_row = next(r for r in mutated_js if r["case_id"] == "cov_2025_NY_single_90k")
    assert FEDERAL_MEDICARE_WAGES_ID in ny_row["assumptions"]
    ny_row["assumptions"].remove(FEDERAL_MEDICARE_WAGES_ID)
    mutated = compare_runs(cases, py_rows, mutated_js, py_hashes, js_hashes)
    post_ny = next(
        m
        for m in mutated["assumption_mismatches"]
        if m["case_id"] == "cov_2025_NY_single_90k"
    )
    assert FEDERAL_MEDICARE_WAGES_ID in post_ny["python_only"]
    assert set(pre_ny["python_only"]) < set(post_ny["python_only"])

    # Live unexpected disclosure and unexpected zero-vs-null mutation on NY.
    unexpected_js = deepcopy(js_rows)
    ny_row2 = next(r for r in unexpected_js if r["case_id"] == "cov_2025_NY_single_90k")
    ny_row2["assumptions"].append("synthetic.unexpected_disclosure")
    ny_row2["monetary"]["federal_amt"] = None
    unexpected_report = compare_runs(
        cases, py_rows, unexpected_js, py_hashes, js_hashes
    )
    post_ny2 = next(
        m
        for m in unexpected_report["assumption_mismatches"]
        if m["case_id"] == "cov_2025_NY_single_90k"
    )
    assert post_ny2["node_only"] == ["synthetic.unexpected_disclosure"]
    assert any(
        d["case_id"] == "cov_2025_NY_single_90k" and d["field"] == "federal_amt"
        for d in unexpected_report["zero_vs_null_diffs"]
    )

"""Backend isolation when a packaged manifest cannot be trusted."""

import subprocess
import sys
from textwrap import dedent

import pytest

VERIFY_IN_FRESH_PROCESS = dedent(
    """\
    import json
    import sys
    from pathlib import Path

    scenario = sys.argv[1]
    original = Path.read_bytes
    reads = []
    def read_bytes(self):
        if self.name.startswith("us_tax_graph_"):
            reads.append(self.name)
        if self.name == "us_tax_graph_2024.manifest.json":
            if scenario == "missing":
                raise FileNotFoundError(self)
            if scenario == "malformed":
                return b"{"
            manifest = json.loads(original(self))
            if scenario == "tampered_declaration":
                manifest["forms"][0]["facts"][0]["description"] = "Altered declaration"
            elif scenario == "wrong_year":
                manifest["year"] = 2025
            elif scenario == "wrong_schema":
                manifest["schema_version"] += 1
            return json.dumps(manifest).encode()
        return original(self)
    Path.read_bytes = read_bytes

    from tenforty import state_facts
    from tests.fixtures.ots_reference import evaluate_return, evaluate_returns

    assert state_facts.MS(taxpayer_adjusted_gross_income=1).supplied() == {
        "taxpayer_adjusted_gross_income": 1
    }
    assert reads == [], reads
    args = dict(year=2024, w2_income=50_000, backend="ots")
    assert evaluate_return(**args).federal_total_tax > 0
    assert evaluate_returns(**args).height == 1
    # A childless wage earner can fall inside the graph's EIC screen.
    assert evaluate_returns(**(args | {"w2_income": 10000})).height == 1
    assert reads == [], reads

    assert evaluate_return(year=2025, w2_income=50_000, backend="graph").federal_total_tax > 0
    assert not any("2024" in name for name in reads), reads
    try:
        evaluate_return(year=2024, w2_income=50_000, backend="graph")
    except ValueError as error:
        assert "2024 graph/manifest identity check failed" in str(error), error
    else:
        raise AssertionError("2024 graph evaluation accepted an invalid sidecar")
    assert "us_tax_graph_2024.manifest.json" in reads, reads
    assert evaluate_return(**args).federal_total_tax > 0
    """
)


@pytest.mark.requires_graph
@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
@pytest.mark.parametrize(
    "scenario",
    ["missing", "malformed", "tampered_declaration", "wrong_year", "wrong_schema"],
)
def test_ots_ignores_unused_sidecar_but_graph_refuses_at_first_use(scenario):
    """Check explicit OTS and verified graph routing in a fresh interpreter."""
    child = subprocess.run(
        [sys.executable, "-c", VERIFY_IN_FRESH_PROCESS, scenario],
        capture_output=True,
        text=True,
        check=False,
        timeout=30,
    )
    assert child.returncode == 0, child.stdout + child.stderr

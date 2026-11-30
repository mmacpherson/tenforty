"""The EIC dependency refusal follows the verified evaluator snapshot."""

import json

import pytest

from tenforty.backends import graph
from tenforty.models import TaxReturnInput, UnsupportedInputError

MO_TOTAL = "mo_1040_L32_mo_total_tax"


@pytest.mark.requires_graph
@pytest.mark.parametrize("change", ["replace", "remove"])
def test_eic_dependency_check_uses_the_loaded_verified_snapshot(
    tmp_path, monkeypatch, change
):
    """A later disk change cannot replace the graph used for EIC policy."""
    year = 2024
    source = graph._forms_dir()
    filename = f"us_tax_graph_{year}.json"
    disk_graph = tmp_path / filename
    original_bytes = (source / filename).read_bytes()
    disk_graph.write_bytes(original_bytes)
    manifest = disk_graph.with_suffix(".manifest.json")
    manifest.write_bytes((source / manifest.name).read_bytes())
    monkeypatch.setattr(graph, "_forms_dir", lambda: tmp_path)
    graph._load_resolved_graph_snapshot.cache_clear()
    graph.nodes_depending_on.cache_clear()
    try:
        snapshot = graph._load_resolved_graph(year)
        if change == "remove":
            disk_graph.unlink()
        else:
            replacement = json.loads(original_bytes)
            output = next(
                node
                for node in replacement["nodes"].values()
                if node.get("name") == MO_TOTAL
            )
            output["op"] = {"type": "literal", "value": {"n": "0", "d": "1"}}
            disk_graph.write_text(json.dumps(replacement), encoding="utf-8")

        assert graph._load_resolved_graph(year) is snapshot
        backend = graph.GraphBackend()
        model = TaxReturnInput(year=year, state="MO", w2_income=50_000)
        with pytest.raises(UnsupportedInputError, match="earned income credit"):
            backend._output_nodes(model, "state_total_tax")
        determined = model.model_copy(update={"eitc_eligible": False})
        assert backend._output_nodes(determined, "state_total_tax") == [MO_TOTAL]
    finally:
        graph.nodes_depending_on.cache_clear()
        graph._load_resolved_graph_snapshot.cache_clear()


def test_eic_dependency_cache_tracks_the_verified_source(monkeypatch):
    """A new snapshot for one year owns a different dependency closure."""
    nodes = {
        "0": {"name": "test_credit", "op": {"type": "input"}},
        "1": {
            "name": "test_total",
            "op": {"type": "add", "left": 0, "right": 0},
        },
    }
    source = json.dumps({"nodes": nodes})
    monkeypatch.setattr(
        graph, "_load_resolved_graph_snapshot", lambda year: (None, source)
    )
    assert graph.nodes_depending_on(2024, "test_credit") == {
        "test_credit",
        "test_total",
    }

    nodes["1"]["op"] = {"type": "literal", "value": {"n": "0", "d": "1"}}
    source = json.dumps({"nodes": nodes})
    assert graph.nodes_depending_on(2024, "test_credit") == {"test_credit"}

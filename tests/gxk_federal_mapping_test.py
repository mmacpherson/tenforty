"""Keep the private Rust federal mapping witness tied to the Python source."""

import json
from pathlib import Path

from tenforty.mappings import NATURAL_TO_NODES, federal_nodes_for


def test_private_federal_mapping_matches_shared_routes():
    """Validate both years against the runtime mapping helper."""
    fixture = Path(__file__).with_name("fixtures") / "gxk_federal_mappings.json"
    assert json.loads(fixture.read_text()) == {
        str(year): {
            natural: federal_nodes_for(natural, year) for natural in NATURAL_TO_NODES
        }
        for year in (2024, 2025)
    }

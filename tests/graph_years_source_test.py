"""The generated declarations are the one source of the graph years tenforty ships.

Every other year list names a separate capability and must stay inside them.
"""

from __future__ import annotations

import importlib.util
import json
import re
from pathlib import Path

import pytest

from tenforty import _exact_federal_qa, _exact_ms_preflight_qa, guides, routing
from tenforty.backends.graph import GraphBackend
from tenforty.form_manifest import FORMS_DIR, manifest_years
from tenforty.graph_scope import GRAPH_SCOPE_YEARS
from tenforty.models import FederalYear

REPO_ROOT = Path(__file__).resolve().parents[1]
SHIPPED_RS = REPO_ROOT / "crates/tenforty-graph/src/shipped.rs"
BROWSER_CONTRACT = REPO_ROOT / "crates/tenforty-graph/demo/browser_contract.json"
SMOKE_INSTALLED = REPO_ROOT / "scripts/smoke_installed.py"

MULTISTATE_YEARS = frozenset(manifest_years())
FEDERAL_YEARS = tuple(y.value for y in FederalYear)
SHIPPED_YEARS = MULTISTATE_YEARS.union(FEDERAL_YEARS)


def _years_on_disk(pattern: str) -> frozenset[int]:
    matches = (re.fullmatch(pattern, path.name) for path in FORMS_DIR.iterdir())
    return frozenset(int(match.group(1)) for match in matches if match)


def _shipped_rs_years() -> frozenset[int]:
    return frozenset(
        int(year)
        for year in re.findall(
            r"us_tax_graph_(\d{4})\.", SHIPPED_RS.read_text(encoding="utf-8")
        )
    )


def _smoke_required_graph_years() -> frozenset[int]:
    spec = importlib.util.spec_from_file_location("smoke_installed", SMOKE_INSTALLED)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module.REQUIRED_YEARS["graph"]


def test_shipped_years_are_declared():
    """The generated declarations name at least one graph year."""
    assert SHIPPED_YEARS


@pytest.mark.parametrize(
    "pattern",
    [r"us_tax_graph_(\d{4})\.json", r"us_tax_graph_(\d{4})\.manifest\.json"],
)
def test_shipped_years_match_graph_files(pattern):
    """Each declared year has its graph and manifest in forms/, and no other year does."""
    assert _years_on_disk(pattern) == MULTISTATE_YEARS
    extra = FORMS_DIR.parent / "federal"
    assert {
        int(m[1]) for f in extra.iterdir() if (m := re.fullmatch(pattern, f.name))
    } == set(FEDERAL_YEARS)


def test_router_and_backend_read_the_shipped_years():
    """Routing and the graph backend take their years from the declarations."""
    assert routing.GRAPH_YEARS == manifest_years() + FEDERAL_YEARS
    assert GraphBackend.supported_years == manifest_years() + FEDERAL_YEARS


CAPABILITY_YEARS = {
    "routing.AUTO_GRAPH_YEARS": lambda: routing.AUTO_GRAPH_YEARS,
    "graph_scope.GRAPH_SCOPE_YEARS": lambda: GRAPH_SCOPE_YEARS,
    "guides._GUIDE_YEARS": lambda: guides._GUIDE_YEARS,
    "_exact_federal_qa._NATURAL_SOLVE_YEARS": lambda: (
        _exact_federal_qa._NATURAL_SOLVE_YEARS
    ),
    "_exact_ms_preflight_qa._PREPARED_MS_YEARS": lambda: (
        _exact_ms_preflight_qa._PREPARED_MS_YEARS
    ),
    "browser_contract.json supported_years": lambda: json.loads(
        BROWSER_CONTRACT.read_text(encoding="utf-8")
    )["supported_years"],
    "smoke_installed.REQUIRED_YEARS['graph']": _smoke_required_graph_years,
    "shipped.rs embedded years": _shipped_rs_years,
}


@pytest.mark.parametrize("name", CAPABILITY_YEARS)
def test_capability_years_are_shipped(name):
    """A narrower year capability never names a year without a shipped graph."""
    years = frozenset(CAPABILITY_YEARS[name]())
    assert years, f"{name} lists no years"
    assert years <= SHIPPED_YEARS, (
        f"{name} lists unshipped years {years - SHIPPED_YEARS}"
    )

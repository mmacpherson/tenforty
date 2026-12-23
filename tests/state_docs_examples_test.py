"""Execute the Quick start Python examples in all 15 in-scope state documentation pages."""

import re
from pathlib import Path

import pytest

from tenforty.graph_scope import IN_SCOPE, NO_INCOME_TAX_STATES

DOCS_STATES = Path(__file__).resolve().parent.parent / "docs" / "states"
STATE_PAGES = (
    "AZ",
    "CA",
    "IL",
    "IN",
    "MA",
    "ME",
    "MI",
    "MS",
    "NC",
    "NJ",
    "NY",
    "OH",
    "OR",
    "PA",
    "VA",
)
_QUICK_START_SECTION = re.compile(
    r"^## Quick start\s*\n(.*?)(?=^## |\Z)",
    re.MULTILINE | re.DOTALL,
)
_PYTHON_BLOCK = re.compile(r"``` ?python\n(.*?)```", re.DOTALL)


def _quick_start_blocks(state: str) -> list[str]:
    text = (DOCS_STATES / f"{state}.md").read_text(encoding="utf-8")
    section = _QUICK_START_SECTION.search(text)
    if section is None:
        return []
    return _PYTHON_BLOCK.findall(section.group(1))


def test_quick_start_harness_covers_all_in_scope_income_tax_states() -> None:
    """STATE_PAGES matches every income-tax state admitted to graph_scope."""
    expected = tuple(
        sorted(
            {
                state.value
                for state, _year in IN_SCOPE
                if state not in NO_INCOME_TAX_STATES
            }
        )
    )
    assert STATE_PAGES == expected


@pytest.mark.parametrize("state", STATE_PAGES)
def test_state_page_python_examples_run(state: str) -> None:
    """Every Quick start Python block in the 15 state pages executes cleanly."""
    blocks = _quick_start_blocks(state)
    assert blocks, f"docs/states/{state}.md has no python Quick start example"
    namespace: dict[str, object] = {}
    for block in blocks:
        exec(compile(block, f"docs/states/{state}.md", "exec"), namespace)

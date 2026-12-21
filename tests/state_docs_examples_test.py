"""Execute the Quick start Python examples in the 11 state documentation pages."""

import re
from pathlib import Path

import pytest

DOCS_STATES = Path(__file__).resolve().parent.parent / "docs" / "states"
STATE_PAGES = ("OH", "VA", "NC", "NY", "NJ", "MA", "PA", "CA", "AZ", "OR", "MI")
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


@pytest.mark.parametrize("state", STATE_PAGES)
def test_state_page_python_examples_run(state: str) -> None:
    """Every Quick start Python block in the 11 state pages executes cleanly."""
    blocks = _quick_start_blocks(state)
    assert blocks, f"docs/states/{state}.md has no python Quick start example"
    namespace: dict[str, object] = {}
    for block in blocks:
        exec(compile(block, f"docs/states/{state}.md", "exec"), namespace)

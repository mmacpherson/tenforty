"""A state's page in docs/states names every fact and assumption it registers.

A state without a page is not checked yet; once its page exists, a new fact
field or assumption id for that state fails here until the page names it.
"""

from __future__ import annotations

from pathlib import Path

import pytest

from tenforty import state_facts
from tenforty.form_manifest import jurisdiction_form
from tenforty.models import OTSYear

PAGES = Path(__file__).resolve().parents[1] / "docs" / "states"
STATES_WITH_PAGES = sorted(page.stem for page in PAGES.glob("*.md"))


def _fact_fields(state: str) -> set[str]:
    return {
        descriptor.name
        for descriptor in state_facts.registered_descriptors()
        if descriptor.state == state
    }


def _assumption_ids(state: str) -> set[str]:
    prefix = f"{state.lower()}."
    ids = {
        decision.subject
        for decision in state_facts.DEFAULT_INVENTORY
        if decision.subject.startswith(prefix)
    }
    ids |= {
        convention.id
        for convention in state_facts._CONVENTIONS
        if convention.state == state
    }
    for year in OTSYear:
        form = jurisdiction_form(year.value, state)
        if form is not None:
            ids |= {convention["id"] for convention in form.get("conventions", ())}
            ids |= {convention["id"] for convention in form.get("line_conventions", ())}
    return ids


def test_pennsylvania_has_a_page():
    """The first page exists, so the check below is not vacuous."""
    assert "PA" in STATES_WITH_PAGES


@pytest.mark.parametrize("state", STATES_WITH_PAGES)
def test_page_names_every_fact_and_assumption(state):
    """Every registered fact field and assumption id appears on the page."""
    page = (PAGES / f"{state}.md").read_text()
    registered = _fact_fields(state) | _assumption_ids(state)
    assert registered, f"{state} has a page but registers nothing to document"
    missing = sorted(name for name in registered if f"`{name}" not in page)
    assert not missing, f"docs/states/{state}.md does not name {missing}"

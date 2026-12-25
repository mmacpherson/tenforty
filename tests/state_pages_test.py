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
from tests.fixtures.readme_links import link_targets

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
            ids |= {entry["id"] for entry in form["reported_when"]}
    return ids


def test_pennsylvania_has_a_page():
    """The first page exists, so the check below is not vacuous."""
    assert "PA" in STATES_WITH_PAGES


@pytest.mark.parametrize("state", STATES_WITH_PAGES)
def test_page_names_every_fact_and_assumption(state):
    """Every registered fact field and assumption id appears on the page."""
    page = (PAGES / f"{state}.md").read_text(encoding="utf-8")
    registered = _fact_fields(state) | _assumption_ids(state)
    assert registered, f"{state} has a page but registers nothing to document"
    missing = sorted(name for name in registered if f"`{name}" not in page)
    assert not missing, f"docs/states/{state}.md does not name {missing}"


README = PAGES.parents[1] / "README.md"
# The README links into the repository by absolute URL, inline or by reference
# definition, so the links also work on PyPI; tests/readme_examples_test.py
# checks that each target exists.
REPOSITORY = "https://github.com/mmacpherson/tenforty/blob/main/"


def _readme_link_targets() -> list[str]:
    targets, undefined = link_targets(README.read_text(encoding="utf-8"))
    assert not undefined, f"README.md uses undefined link labels {undefined}"
    return targets


STATE_FACTS_INDEX = PAGES.parent / "state-facts.md"


@pytest.mark.parametrize("state", STATES_WITH_PAGES)
def test_readme_and_index_link_every_state_page(state):
    """A new user finds every state page from the README and the facts index."""
    assert f"{REPOSITORY}docs/states/{state}.md" in _readme_link_targets()
    assert f"](states/{state}.md)" in STATE_FACTS_INDEX.read_text(encoding="utf-8")


def _required_facts() -> set[tuple[str, str]]:
    required = set()
    for year in OTSYear:
        for state in STATES_WITH_PAGES:
            form = jurisdiction_form(year.value, state)
            for fact in (form or {}).get("facts", ()):
                if fact["kind"] == "state" and any(
                    policy["absence"] == "required" for policy in fact["policies"]
                ):
                    required.add((state, fact["field"]))
    return required


def test_state_facts_index_names_every_fact_required_without_a_default():
    """Each state fact with no default, needed before a return computes.

    The README names the states and links this index, which names each fact.
    """
    required = _required_facts()
    assert ("IN", "county_code") in required
    assert f"{REPOSITORY}docs/state-facts.md" in _readme_link_targets()
    text = " ".join(STATE_FACTS_INDEX.read_text(encoding="utf-8").split())
    missing = sorted(
        (state, field)
        for state, field in required
        if f"state_facts.{state}(" not in text or field not in text
    )
    assert not missing, f"docs/state-facts.md does not name {missing}"

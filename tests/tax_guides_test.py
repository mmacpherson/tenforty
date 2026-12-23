"""Check installed guide content against the public API and published pages."""

import inspect
import json
from dataclasses import asdict
from pathlib import Path

import pytest

import tenforty as tf

PAGES = Path(__file__).resolve().parents[1] / "docs" / "guides"


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(("state", "page"), [(None, "federal"), ("IN", "indiana")])
def test_same_guide_for_reader_and_assistant(year, state, page):
    """Every checklist field has a prompt and the same public name as its input."""
    checklist = tf.guide(year=year, state=state)
    path = PAGES / f"{page}-{year}.md"
    assert path.read_text(encoding="utf-8") == f"{checklist}\n", (
        "Run scripts/generate_tax_guides.py"
    )
    data = json.loads(json.dumps(asdict(checklist)))
    assert data["year"] == year and data["state"] == state
    names = [name for q in data["questions"] for name in q["inputs"]]
    assert sorted(names) == sorted(
        checklist.required_inputs
        + checklist.conditional_inputs
        + checklist.optional_inputs
    )
    assert all(q["prompt"] in str(checklist) for q in data["questions"])
    if state:
        assert set(names) == {f.name for f in tf.state_facts.available(state, year)}
        assert checklist.required_inputs == ("county_code",)
        assert set(checklist.conditional_inputs) == {
            "taxable_other_income",
            "taxable_exempt_interest",
            "additional_exemption_children",
            "first_time_additional_exemption_children",
        }
        assert set(checklist.optional_inputs) == {"rent_paid", "property_tax_paid"}
        assert dict(checklist.sources)["CT-40 county codes"].endswith(
            {2024: "=16337", 2025: "=16902"}[year]
        )
    else:
        assert set(names) <= set(inspect.signature(tf.evaluate_return).parameters)
        assert {"w2_income", "filing_status", "num_ctc_dependents"} <= set(names)
        for name in ("qualified_tips", "qualified_overtime", "vehicle_loan_interest"):
            assert (name in names) == (year == 2025)
        assert all(url.endswith(f"--{year}.pdf") for _, url in checklist.sources)


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", [None, "IN"])
def test_run_guide_example(year, state):
    """The printed call runs without any context from the surrounding page."""
    checklist = tf.guide(year=year, state=state)
    namespace = {}
    exec(checklist.example, namespace)
    result = namespace["result"]
    assert result.federal_total_tax is not None
    if state:
        assert result.state_total_tax is not None


@pytest.mark.parametrize(
    ("year", "state"),
    [(2023, None), (2025, "CA")],
)
def test_missing_guide_never_substitutes_another_year_or_jurisdiction(year, state):
    """Only documented guides can be selected."""
    with pytest.raises(ValueError, match="Guides cover"):
        tf.guide(year=year, state=state)


@pytest.mark.parametrize(("year", "state"), [(2026, "IN"), (2023, "IN"), (2025, "CT")])
def test_unsupported_return_is_distinct_from_missing_guide(year, state):
    """An unsupported return gets the same refusal as the default route."""
    with pytest.raises(tf.UnsupportedReturnError):
        tf.guide(year=year, state=state)


@pytest.mark.parametrize(("year", "state"), [(2024.5, None), (2025, "")])
def test_invalid_selector(year, state):
    """Avoid treating a fractional year or empty state as a valid selection."""
    with pytest.raises(ValueError, match="integer year"):
        tf.guide(year=year, state=state)

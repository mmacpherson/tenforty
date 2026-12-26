"""Check installed guide content against the public API and published pages."""

import inspect
import json
from dataclasses import asdict
from importlib.resources import files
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


@pytest.mark.parametrize("year", [2024, 2025])
def test_indiana_counties_match_published_county_table(year):
    """Match the Indiana page and check CT-40 codes outside the sample return."""
    checklist = tf.guide(year=year, state="IN")
    rows = (PAGES.parent / "states" / "IN.md").read_text(encoding="utf-8").splitlines()
    table = {}
    for row in rows:
        if row.startswith("| ") and row.split("|")[1].strip().isdigit():
            _, code, name, *_ = row.split("|")
            table[name.strip().casefold()] = int(code)
    assert len(checklist.county_codes) == len(table) == 92
    assert {name.casefold(): code for name, code in checklist.county_codes} == table
    assert checklist.county_code(" Tippecanoe County ") == 79
    assert checklist.county_code("ST. JOSEPH") == 71
    for alias, code in (
        ("Saint Joseph", 71),
        ("St Joseph County", 71),
        ("La Porte", 46),
        ("De Kalb", 17),
        ("La Grange", 44),
    ):
        assert checklist.county_code(alias) == code
    with pytest.raises(ValueError, match="Unknown county"):
        checklist.county_code("Tippeca")
    with pytest.raises(ValueError, match="no county codes"):
        tf.guide(year=year).county_code("Tippecanoe")


def test_interview_asks_whether_someone_can_claim_you():
    """The dependent-filer question follows blindness and names the worksheet."""
    questions = tf.guide(year=2025).questions
    claimable = next(q for q in questions if "filer_claimable_as_dependent" in q.inputs)
    assert claimable.inputs == (
        "filer_claimable_as_dependent",
        "spouse_claimable_as_dependent",
    )
    assert "Standard Deduction Worksheet for Dependents" in claimable.prompt
    assert "cannot claim dependents" in claimable.prompt
    blind = next(q for q in questions if "filer_blind" in q.inputs)
    assert questions.index(claimable) == questions.index(blind) + 1


def test_interview_asks_about_blindness_beside_age():
    """The blind boxes are asked, with the IRS definition, for filer and spouse."""
    questions = tf.guide(year=2025).questions
    blind = next(q for q in questions if "filer_blind" in q.inputs)
    assert blind.inputs == ("filer_blind", "spouse_blind")
    assert "20/200" in blind.prompt and "20 degrees" in blind.prompt
    assert "no gross income" in blind.prompt and "not filing a return" in blind.prompt
    assert "cannot be claimed as a dependent" in blind.prompt
    age = next(q for q in questions if "filer_65_or_older" in q.inputs)
    assert questions.index(blind) == questions.index(age) + 1


def test_interview_asks_about_retirement_income_and_its_stops():
    """Each new input is asked, with the cases tenforty does not compute."""
    questions = tf.guide(year=2025).questions
    benefits = next(q for q in questions if "social_security_benefits" in q.inputs)
    assert benefits.inputs == ("social_security_benefits", "lived_with_spouse")
    assert "lump-sum" in benefits.prompt and "Form 2555" in benefits.prompt
    distributions = next(q for q in questions if "taxable_pensions" in q.inputs)
    assert "never assumed" in distributions.prompt
    for stop in ("Form 5329", "required minimum distribution", "Form 4972"):
        assert stop in distributions.prompt
    assert any(q.inputs == ("unemployment_compensation",) for q in questions)


@pytest.mark.parametrize("year", [2024, 2025])
def test_interview_asks_about_residency_first(year):
    """Federal and state residency is the first question, with the consequence stated."""
    checklist = tf.guide(year=year)
    first = checklist.questions[0]
    assert first.inputs == ()
    for phrase in (
        f"US citizen or resident alien (green card test or substantial presence test) for all of {year}?",
        "On a joint return, was the spouse too?",
        "chose to be treated as US residents for the entire year",
        "If the filer, or on a joint return either spouse, was otherwise a nonresident alien or a dual-status alien, stop",
        "A nonresident spouse on a separate return, or a nonresident dependent, does not by itself put the return out of scope.",
        "not Form 1040-NR or a dual-status return",
        "no standard deduction",
        "joint or head of household status",
        "flat 30% or a lower treaty rate",
        "too high or too low",
        "was each person filing the state return a full-year resident of that state for its income tax?",
        "Part-year resident and nonresident state returns are not computed.",
    ):
        assert phrase in first.prompt
    rendered = str(checklist)
    assert f"- {first.prompt}\n" in rendered and f"- {first.prompt} (" not in rendered
    assert "US citizens and resident aliens" in checklist.summary
    coverage = " ".join((PAGES.parent / "coverage.md").read_text("utf-8").split())
    assert "## Residency" in (PAGES.parent / "coverage.md").read_text("utf-8")
    for phrase in (
        "Form 1040-NR",
        "dual-status",
        "Part-year resident and nonresident state returns are not computed.",
        "https://www.irs.gov/pub/irs-prior/p519--2025.pdf",
        "https://www.irs.gov/pub/irs-prior/i1040nr--2025.pdf",
        "Certain US-source income that is not effectively connected with a US trade or business is taxed at a flat 30% or a lower treaty rate (Publication 519, p. 30)",
        "deliberately does not yet admit a couple relying on a section 6013(g) or (h) election",
    ):
        assert phrase in coverage
    reference = (PAGES.parent / "api-reference.md").read_text("utf-8")
    for row in ("| `filing_status`", "| `state`"):
        line = next(line for line in reference.splitlines() if line.startswith(row))
        assert "[Residency](coverage.md#residency)" in line
    package = " ".join(tf.__doc__.split())
    assert "resident aliens all year" in package and "Form 1040-NR" in package


def test_interview_checks_scope_before_mapping_a_sale():
    """Keep account type and joint residency in the questions an assistant sees."""
    federal = tf.guide(year=2025)
    sale = next(q for q in federal.questions if "long_term_capital_gains" in q.inputs)
    assert "retirement account" in sale.prompt and "adjusted basis" in sale.prompt
    indiana = tf.guide(year=2025, state="IN")
    county = next(q for q in indiana.questions if "county_code" in q.inputs)
    assert "full-year" in county.prompt and "both spouses" in county.prompt
    assert "different counties" in county.prompt


@pytest.mark.parametrize("year", [2024, 2025])
def test_federal_guide_says_what_is_left_out(year):
    """Name the items with no input and point to the coverage page."""
    checklist = tf.guide(year=year)
    left_out = " ".join(checklist.limitations)
    for phrase in (
        "left out of the result, without a warning or a record in `result.assumptions`",
        "other than the deductible half of self-employment tax",
        "education, child and dependent care and saver's credits",
        "records each such provision as not applied",
        "state.blindness.provision_not_researched",
        "limited standard deduction of the Standard Deduction Worksheet for Dependents",
        "federal.form_8615.not_applied",
        "state.claimable_dependent.provision_not_researched",
        "a nonresident or dual-status alien is computed as a full-year resident",
        "self-employment tax is not worked out per spouse and can be too high or too low",
        "28% rate gain and unrecaptured section 1250 gain are taken as the Schedule D line 18 and 19 amounts",
        "either amount with a short-term loss is refused",
        "docs/coverage.md",
        "https://github.com/mmacpherson/tenforty/blob/main/docs/coverage.md",
        "state.retirement_income.not_applied",
        "the under-65 disability route",
    ):
        assert phrase in left_out
        assert phrase in str(checklist)
    assert (PAGES.parent / "coverage.md").is_file()


def test_skill_asks_about_left_out_items():
    """The shipped skill asks about omitted items and reports their direction."""
    skill = files(tf).joinpath(".agents/skills/tenforty/SKILL.md").read_text("utf-8")
    text = " ".join(skill.split())
    assert "Ask about the gaps in the guide's limitations that could apply" in text
    assert "A federal return with one is not refused" in text
    assert "not already included through a documented workaround" in text
    assert "Give a direction only where the coverage page gives one" in text
    assert "outside scope" in text
    assert "Ask about residency first" in text
    assert "https://github.com/mmacpherson/tenforty/blob/main/docs/coverage.md" in text

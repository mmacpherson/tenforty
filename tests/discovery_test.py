"""Exercise public discovery using only installed data."""

import inspect
import re
from importlib.resources import files

import pytest
from pydantic import ValidationError

import tenforty as tf


def test_index_and_all_checklists():
    """Every advertised route has an offline checklist without issue references."""
    index = tf.guide()
    assert set(index.states) == set(range(2018, 2027))
    assert "tf.guide(year=" in str(index)
    assert "IA" in index.opt_in[2025]
    for year, states in index.states.items():
        for state in (None, *states, *index.opt_in[year]):
            guide = tf.guide(year, state)
            assert guide.year == year and guide.state == state
            text = str(guide)
            assert not re.search(r"tenforty-[a-z0-9]", text)
            if state in index.opt_in[year]:
                assert "allow_unvalidated=True" in text and 'backend="graph"' in text
            if state:
                assert guide.omissions and "## What this leaves out" in text
                assert not re.search(r"(?<!/)\bdocs/validation/", text)
                assert "Defaults to zero when optional" not in text
                for field in tf.state_facts.available(state, year):
                    source = re.sub(
                        r"(?<!/)\bdocs/",
                        "https://github.com/mmacpherson/tenforty/blob/main/docs/",
                        field.source,
                    )
                    assert field.name in text and source in text
                    assert field.name in getattr(tf.state_facts, state).__doc__
                    assert "tenforty-" not in repr(field)
    with pytest.raises(ValueError, match="integer year"):
        tf.guide(state="OH")
    with pytest.raises(tf.UnsupportedReturnError) as error:
        tf.guide(2026, "OH")
    assert all(s in str(error.value) for s in index.states[2026])


def test_household_prompts():
    """Find state triggers and pension inputs without guessing a field name."""
    ca = str(tf.guide(2025, "CA"))
    assert "incentive_stock_option_gains" in ca and "alternative_minimum_tax" in ca
    for state, name in (
        ("OH", "retirement_income"),
        ("MI", "subtractions"),
        ("IL", "other_subtractions"),
    ):
        assert name in tf.guide(2025, state).summary
    for year in (2025, 2026):
        assert "senior deduction automatically" in str(tf.guide(year))


@pytest.mark.requires_graph
def test_installed_walkthrough():
    """The entire Python block works in an installed distribution."""
    start = files(tf).joinpath("AGENTS_START_HERE.md").read_text("utf-8")
    namespace = {}
    exec(start.split("```python")[1].split("```")[0], namespace)
    assert namespace["review"].ok
    assert namespace["result"].assumptions == namespace["review"].assumptions
    assert (
        inspect.signature(tf.check).parameters
        == inspect.signature(tf.evaluate_return).parameters
    )


@pytest.mark.requires_graph
def test_all_input_problems():
    """A household can answer each independent question in one pass."""
    args = dict(
        year=2025,
        state="IN",
        num_dependents=2,
        pensions=10_000,
        ira_distributions=5_000,
    )
    review = tf.check(**args)
    assert not review.ok and not review.assumptions
    assert {p.input for p in review.problems} == {
        "taxable_pensions",
        "taxable_ira_distributions",
        "state_facts.IN.county_code",
        "state_facts.IN.additional_exemption_children",
        "state_facts.IN.first_time_additional_exemption_children",
    }
    assert all(p.code and p.message and p.how_to_fix for p in review.problems)
    assert {
        p.input
        for p in tf.check(
            state="CA", tax_exempt_interest=200, incentive_stock_option_gains=100
        ).problems
    } >= {
        "state_facts.CA.taxable_exempt_interest",
        "state_facts.CA.alternative_minimum_tax",
    }
    invalid = tf.check(w2_income=-1, num_dependents=-2)
    assert {p.input for p in invalid.problems} == {"w2_income", "num_dependents"}


@pytest.mark.parametrize(
    "args,kind",
    [
        (dict(wages=50), TypeError),
        (dict(w2_income=-1), ValidationError),
        (dict(state="IN"), tf.UnsupportedInputError),
    ],
)
@pytest.mark.requires_graph
def test_next_call(args, kind):
    """Give an executable next step without changing the catch contract."""
    args = {"year": 2025, "state": "OH", **args}
    with pytest.raises(kind) as caught:
        tf.evaluate_return(**args)
    error = caught.value
    assert error.code and error.identifier
    assert error.next_call == f'tf.guide(year=2025, state="{args["state"]}")'
    if kind is ValidationError:
        assert type(error) is ValidationError
        if hasattr(error, "add_note"):
            assert error.__notes__[-1].endswith(error.next_call)
    else:
        assert str(error).endswith(error.next_call)
    report = tf.check(**args)
    assert not report.ok and error.next_call in report.problems[0].how_to_fix


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "year,joint_limit", [(2024, 66819), (2025, 68675), (2026, 70244)]
)
def test_upper_credit_limit(year, joint_limit):
    """Published table entries, joint, three or more children, IRS AGI limits.

    https://www.irs.gov/credits-deductions/individuals/earned-income-tax-credit/earned-income-and-earned-income-tax-credit-eitc-tables
    """
    args = dict(year=year, filing_status="Married/Joint", num_dependents=2)
    for wages in (joint_limit, 163_000):
        assert (
            tf.evaluate_return(**args, w2_income=wages).federal_earned_income_credit
            == 0
        )
        assert (
            tf.evaluate_returns(**args, w2_income=[wages])[
                "federal_earned_income_credit"
            ][0]
            == 0
        )
    assert (
        tf.evaluate_return(**args, w2_income=20_000).federal_earned_income_credit
        is None
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025, 2026])
def test_household_omissions(year):
    """Explain exclusions only to affected households."""
    args = dict(year=year, w2_income=60_000)
    result = tf.evaluate_return(**args, num_dependents=1, rental_income=4000)
    text = " ".join(r.text for r in result.assumptions)
    assert "child and dependent care credit" in text
    assert "rental" in text and ("business income" in text or "QBI" in text)
    assert "tenforty-" not in text
    assert not any(
        "care_credit_excluded" in r.id or "rental_profit_excluded" in r.id
        for r in tf.evaluate_return(**args).assumptions
    )
    assert (
        "after the child" in type(result).model_fields["federal_income_tax"].description
    )
    assert (
        "after exemptions"
        in type(result).model_fields["state_adjusted_gross_income"].description
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_retirement_and_interest(year):
    """Avoid warnings about a credit already handled or another year's rate."""
    oh = dict(year=year, state="OH", pensions=30_000, taxable_pensions=30_000)
    key = "state.retirement_income.not_applied"
    assert key in {r.id for r in tf.evaluate_return(**oh).assumptions}
    assert key not in {
        r.id
        for r in tf.evaluate_return(
            **oh, state_facts=tf.state_facts.OH(retirement_income=30000)
        ).assumptions
    }
    records = tf.evaluate_return(
        year=year,
        state="IN",
        state_facts=tf.state_facts.IN(county_code=49),
        w2_income=50_000,
        taxable_interest=1000,
    ).assumptions
    notice = next(r for r in records if "us_obligation_interest" in r.id)
    assert str(year) in notice.text and str(4049 - year) not in notice.text


@pytest.mark.requires_graph
def test_next_calls_are_executable():
    """The displayed call must run for each route, including unknown selections."""
    from tenforty.guidance import next_call

    index = tf.guide()
    for year, states in index.states.items():
        for state in (None, *states, *index.opt_in[year]):
            call = next_call(year, state)
            guide = eval(call, {"tf": tf})
            assert (guide.year, guide.state) == (year, state)
    for fn, kw in [
        (tf.evaluate_return, dict(year=2026, state="CA")),
        (tf.evaluate_returns, dict(year=2025, state="IN")),
        (tf.marginal_rate, dict(year=2026, wrt="unknown")),
        (tf.marginal_rates, dict(year=2026, state="IN")),
        (tf.solve_for_income, dict(year=2026, target_tax=100, state="CA")),
        (tf.evaluate_return, dict(year=2030)),
        (tf.evaluate_return, dict(state="ZZ")),
        (tf.evaluate_return, dict(year=2025, state="IA")),
    ]:
        with pytest.raises((ValueError, TypeError)) as caught:
            fn(**kw)
        error = caught.value
        assert error.code and error.identifier and "tenforty-" not in str(error)
        assert eval(error.next_call, {"tf": tf})
        if kw.get("year") == 2026 and kw.get("state"):
            assert error.next_call == "tf.guide()"


@pytest.mark.requires_graph
def test_conflicting_facts_and_pending_items():
    """Report all independent graph invariants and separate-filer questions."""
    bad = tf.state_facts.IN(
        county_code=99,
        additional_exemption_children=2,
        first_time_additional_exemption_children=3,
    )
    review = tf.check(year=2025, state="IN", num_dependents=1, state_facts=bad)
    assert len([p for p in review.problems if p.code == "invariant_failed"]) == 3
    review = tf.check(
        year=2026,
        filing_status="Married/Sep",
        w2_income=30000,
        qualified_tips=500,
        qualified_overtime=200,
        ira_distributions=500,
        pensions=600,
    )
    assert {p.input for p in review.problems} >= {
        "qualified_tips",
        "qualified_overtime",
        "taxable_pensions",
        "taxable_ira_distributions",
    }


def test_help_has_no_issue_references():
    """Public help text and field descriptions use caller vocabulary."""
    for obj in (
        tf,
        tf.check,
        tf.evaluate_return,
        tf.evaluate_returns,
        tf.marginal_rate,
        tf.marginal_rates,
        tf.solve_for_income,
        tf.guide,
    ):
        assert "tenforty-" not in inspect.getdoc(obj)
    for field in tf.models.TaxReturnInput.model_fields.values():
        assert "tenforty-" not in (field.description or "")


@pytest.mark.parametrize("year", [2024, 2025])
def test_state_checklist_priorities_and_limits(year):
    """Lead with status requirements and separate optional fields from triggers."""
    oh = tf.guide(year, "OH")
    assert oh.questions[0].inputs == ("spouses_both_have_qualifying_income",)
    assert "Required for Married/Joint" in oh.questions[0].prompt
    assert oh.questions[-1].inputs == ("retirement_income",)
    assert "Required whenever schedule_1_income is nonzero" in str(oh)
    assert "dependent_exemptions" in str(oh)
    assert "dependent_exemptions" not in str(tf.guide(year, "ME"))
    for state, terms in {
        "NY": (
            "Pensions",
            "IRA",
            "New York City",
            "Yonkers",
            "Empire State child credit",
        ),
        "IL": ("pension", "IRA", "other_subtractions", "Child Tax Credit"),
        "ME": ("pension", "IRA", "Schedule 1S", "earned income credit"),
        "OH": ("retirement_income", "municipal", "school district"),
    }.items():
        omissions = " ".join(tf.guide(year, state).omissions)
        assert all(term in omissions for term in terms)


def test_provisional_coverage_before_codes():
    """Give the scope before explaining how to recover from a refusal."""
    text = str(tf.guide(2026))
    assert (
        text.index("What the estimate covers")
        < text.index("What this leaves out")
        < text.index("## Refusal codes")
        < text.index("federal_missing_fact")
    )


@pytest.mark.parametrize("year", [2024, 2025])
def test_complete_field_descriptions(year):
    """All descriptor text must survive, including warnings after the first sentence."""
    index = tf.guide()
    for state in (*index.states[year], *index.opt_in[year]):
        checklist = tf.guide(year, state)
        for fact in tf.state_facts.available(state, year):
            description = re.sub(
                r"(?<!/)\bdocs/",
                "https://github.com/mmacpherson/tenforty/blob/main/docs/",
                fact.description,
            )
            question = next(q for q in checklist.questions if fact.name in q.inputs)
            assert description in question.prompt, (state, fact.name)
    assert "Form 140 Schedule A line 11" in str(tf.guide(year, "AZ"))
    assert "Instruction 14" in str(tf.guide(year, "MD"))
    va = str(tf.guide(year, "VA"))
    for term in (
        "$259",
        "line 17 minus line 18",
        "property taxes",
        "$10,000",
        "$40,000",
        "pp. 1-2",
    ):
        assert term in va
    if year == 2025:
        assert "combined federal AGI" in str(tf.guide(year, "GA"))
        assert "lines 1a through 1f" in str(tf.guide(year, "IA"))


def test_choices_and_split_wage_prompts():
    """A caller can choose literal values and see when to provide a zero."""
    for year in tf.guide().states:
        text = str(tf.guide(year))
        for term in (
            "Single",
            "Married/Joint",
            "Married/Sep",
            "Head_of_House",
            "Widow(er)",
            "Auto",
            "Standard",
            "Itemized",
            "warn",
            "ignore",
            "raise",
            "cross",
            "zip",
        ):
            assert term in text
        if year >= 2024:
            assert (
                "both filer_social_security_wages and spouse_social_security_wages are required, even if one is zero"
                in text
            )
            assert (
                "wrt to filer_self_employment_income or spouse_self_employment_income"
                in text
            )


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_retirement_omissions_match_notices(year):
    """The same pension exclusions and credits appear before and after computing."""
    for state, term in {
        "AZ": "29a",
        "CA": "Tier 2",
        "IL": "IL-1040 line 5",
        "IN": "civil service",
        "MA": "contributory",
        "ME": "Schedule 1S",
        "MI": "Form 4884",
        "MS": "nonqualified",
        "NC": "Bailey",
        "NY": "IT-201 line 26",
        "OH": "retirement income credit",
        "OR": "October 1, 1991",
        "PA": "PA-40 line 1a",
        "VA": "code 60",
    }.items():
        result = tf.evaluate_return(
            year=year,
            state=state,
            pensions=30000,
            taxable_pensions=30000,
            state_facts=tf.state_facts.IN(county_code=49) if state == "IN" else None,
        )
        note = next(
            r.text
            for r in result.assumptions
            if r.id == "state.retirement_income.not_applied"
        )
        for text in (note, " ".join(tf.guide(year, state).omissions)):
            assert term in text and "or researched" not in text, state
            if state == "NY":
                assert all(
                    t in text
                    for t in ("Line 29", "59½", "$20,000 per person", "too high")
                )

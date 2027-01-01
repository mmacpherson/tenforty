"""Exercise public discovery using only installed data."""

import inspect
import re
from importlib.metadata import version
from importlib.resources import files
from pathlib import Path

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
            text = guide.full()
            summary = str(guide)
            assert len(summary.encode()) < 3300
            assert "tf.check(" in summary and "filing_status" in summary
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
                    assert source in guide.field(field.name)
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
    assert tf.__version__ == version("tenforty")
    assert len(tf.__doc__.encode()) < 1024
    assert set(dir(tf)) <= set(tf.__all__)
    assert {"guide", "check", "evaluate_return", "__version__"} <= set(dir(tf))
    assert len(dir(tf)) <= 18
    lines = inspect.getdoc(tf).splitlines()[:3]
    for fn in (tf.check, tf.evaluate_return):
        assert inspect.getdoc(fn).splitlines()[:3] == lines
    for doc in (
        Path(__file__).resolve().parents[1] / "README.md",
        files(tf).joinpath(".agents/skills/tenforty/SKILL.md"),
    ):
        example = (
            doc.read_text("utf-8")
            .split("import tenforty as tf", 1)[1]
            .split("```", 1)[0]
        )
        assert example.strip().splitlines() == lines
    outputs = []
    exec("\n".join(lines), {"tf": tf, "print": outputs.append})
    _, review, result = outputs
    assert review.ok
    assert result.assumptions == review.assumptions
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
    assert "Required whenever schedule_1_income is nonzero" in oh.full()
    assert "dependent_exemptions" in str(oh)
    assert "Positive amounts refused for taxable_ira_distributions" in str(
        tf.guide(year, "NJ")
    )
    assert "dependent_exemptions" in oh.full()
    assert "dependent_exemptions" not in tf.guide(year, "ME").full()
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
    text = tf.guide(2026).full()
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
    assert "Form 140 Schedule A line 11" in tf.guide(year, "AZ").full()
    assert "Instruction 14" in tf.guide(year, "MD").full()
    va = tf.guide(year, "VA").full()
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
        assert "combined federal AGI" in tf.guide(year, "GA").full()
        assert "lines 1a through 1f" in tf.guide(year, "IA").full()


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


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025, 2026])
def test_same_care_warning_before_and_after_evaluation(year):
    """The guide, review and estimate agree on what to check separately."""
    args = dict(year=year, w2_income=60000, num_dependents=1, num_ctc_dependents=1)
    review = tf.check(**args)
    result = tf.evaluate_return(**args)
    assert review.ok and not review.blockers
    assert "computable only" in str(review)
    assert result.omissions == review.omissions
    assert result.other_assumptions == review.other_assumptions
    care = next(
        a for a in result.omissions if a.id == "federal.form_2441.care_credit_excluded"
    )
    assert care.affected_total == "federal_total_tax"
    assert "Form 2441" in care.how_to_fix
    guide = tf.guide(year)
    for text in (str(guide), guide.full(), str(review), str(result)):
        assert care.message in text
    assert str(result).index(care.message) < str(result).index("total_tax=")
    assert all(
        a.code == a.id and a.input == a.input_path and a.how_to_fix
        for a in result.assumptions
    )


@pytest.mark.requires_graph
def test_household_briefing_state_and_federal():
    """State omissions and actionable questions survive the short rendering."""
    guide = tf.guide(2025, "OH")
    assert "Married/Joint — spouses_both_have_qualifying_income" in str(guide)
    assert "filer_social_security_wages" in str(guide)
    missing = tf.check(
        year=2025, state="OH", filing_status="Married/Joint", w2_income=120000
    )
    assert not missing.ok and missing.blockers == missing.problems
    assert missing.blockers[0].affected_total == "state_total_tax"
    args = dict(
        year=2025,
        state="NY",
        pensions=43000,
        taxable_pensions=43000,
        filer_65_or_older=True,
    )
    review = tf.check(**args)
    result = tf.evaluate_return(**args)
    assert review.ok and result.omissions == review.omissions
    note = next(
        a for a in review.omissions if a.code == "state.retirement_income.not_applied"
    )
    assert "Leave the pension unchanged" in note.how_to_fix
    for text in (str(tf.guide(2025, "NY")), str(review), str(result)):
        assert note.how_to_fix in text and "Line 29" in text


@pytest.mark.requires_graph
@pytest.mark.parametrize("state", ["OH", "NY", "PA", "NJ", "MA", "OR"])
def test_state_notices_use_the_checklist_text(state):
    """Coverage and household reports use the same local tax or credit notice."""
    from tenforty.briefing import STATE_NOTICES

    args = dict(year=2025, state=state, w2_income=40000, num_dependents=1)
    review = tf.check(**args)
    assert review.ok, review.problems
    result = tf.evaluate_return(**args)
    notices = [a for a in review.omissions if a.code.partition(".")[2] in STATE_NOTICES]
    assert notices
    guide = tf.guide(2025, state)
    for note in notices:
        assert note in result.omissions
        assert note.message in str(guide) and note.message in guide.full()
        assert note.affected_total == "state_total_tax" and note.how_to_fix


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_california_joint_check_has_one_omission_block(year):
    """Each example call labels its own report and prints each omission once."""
    args = dict(
        year=year,
        state="CA",
        filing_status="Married/Joint",
        w2_income=160000,
        num_dependents=2,
        incentive_stock_option_gains=50000,
        state_facts=tf.state_facts.CA(alternative_minimum_tax=2000),
    )
    review = tf.check(**args)
    assert review.ok and review.omissions
    for report, label in [
        (review, "Input check"),
        (tf.evaluate_return(**args), "Return estimate"),
    ]:
        text = str(report)
        assert text.startswith(label)
        assert text.count("Material omissions") == 1
        assert all(text.count(note.message) == 1 for note in report.omissions)


@pytest.mark.requires_graph
def test_blocked_review_keeps_independent_omissions():
    """Only give warnings established by the supplied facts."""
    args = dict(
        year=2025,
        state="NY",
        num_dependents=1,
        w2_income=45000,
        pensions=20000,
        taxable_pensions=20000,
        tax_exempt_interest=50,
    )
    review = tf.check(**args)
    assert not review.ok
    assert {a.code for a in review.omissions} == {
        "federal.form_2441.care_credit_excluded",
        "state.retirement_income.not_applied",
    }
    assert "Form 2441" in str(review) and "Line 29" in str(review)
    complete = tf.check(
        **args, state_facts=tf.state_facts.NY(taxable_exempt_interest=0)
    )
    assert complete.ok
    assert all(a in complete.omissions for a in review.omissions)
    assert not tf.check(**dict(args, num_dependents=0, taxable_pensions=None)).omissions
    assert not tf.check(**dict(args, num_dependents="bad", pensions="bad")).omissions


@pytest.mark.parametrize("year", [2024, 2025, 2026])
def test_field_explains_federal_count(year):
    """Preserve both the interview question and the federal input definition."""
    field = tf.guide(year, "TX").field("num_dependents")
    assert "qualifying children and qualifying relatives" in field
    assert tf.models.TaxReturnInput.model_fields["num_dependents"].description in field


def test_legacy_treasury_prompts_are_available_offline():
    """Reading the two 2023 warnings requires no OTS installation."""
    for state in ("NC", "OH"):
        guide = tf.guide(2023, state)
        assert "U.S. Treasury interest" in str(guide)
        assert "U.S. Treasury interest" in guide.full()


@pytest.mark.parametrize(
    "year",
    [
        pytest.param(2023, marks=pytest.mark.requires_ots),
        pytest.param(2024, marks=pytest.mark.requires_graph),
        pytest.param(2025, marks=pytest.mark.requires_graph),
    ],
)
def test_treasury_prompt_tracks_state_notices(year):
    """Expose the Treasury question even before the household runs a check."""
    states = "NC OH" if year == 2023 else "AZ CA IL IN MA ME MI MS NC NJ NY OH OR PA VA"
    for state in states.split():
        args = dict(year=year, state=state, w2_income=80000, taxable_interest=12500)
        if state == "IN":
            args["state_facts"] = tf.state_facts.IN(county_code=49)
        review = tf.check(**args)
        assert review.ok, review.problems
        note = next(a for a in review.omissions if "us_obligation" in a.code)
        guide = tf.guide(year, state)
        for text in (str(guide), guide.full()):
            assert "U.S. Treasury interest" in text
            if note.input:
                assert note.input.split(".")[-1] in text


@pytest.mark.parametrize("year", [2024, 2025, 2026])
def test_bracket_and_dividend_planning_guidance(year):
    """The result fields and the guide distinguish brackets from planning rates."""
    guide = tf.guide(year)
    bracket = guide.field("federal_tax_bracket")
    assert "marginal_rate()" in bracket and "line 15" in bracket
    assert "total federal taxable income" in bracket and "phase-outs" in bracket
    assert "marginal_rate()" in str(guide)
    assert "qualified dividends" in bracket
    assert "total federal taxable income" in guide.full()
    dividends = guide.field("qualified_dividends")
    for text in (
        guide.full(),
        dividends,
        inspect.getdoc(tf.marginal_rate),
        inspect.getdoc(tf.marginal_rates),
    ):
        assert "ordinary_dividends" in text and "qualified_dividends" in text
        assert "negative" in text and "At or above" in text
        assert "two evaluate_return()" in text
    if year < 2026:
        assert "`state_tax_bracket`" not in tf.guide(year, "IN").full()
        assert "`state_tax_bracket`" in tf.guide(year, "OH").full()
        state = tf.guide(year, "OH").field("state_tax_bracket")
        assert "taxable nonbusiness income" in state
        assert "marginal_rate(output='state_total_tax')" in state


@pytest.mark.parametrize("function", [tf.marginal_rate, tf.marginal_rates])
def test_rate_help_names_what_total_tax_includes(function):
    """Show why a rate can land on either side of the schedule bracket."""
    text = " ".join(inspect.getdoc(function).split())
    for term in (
        "above or below",
        "Additional Medicare Tax",
        "net investment income tax",
        "self-employment tax",
        "AMT",
        "credit phase-outs",
    ):
        assert term in text

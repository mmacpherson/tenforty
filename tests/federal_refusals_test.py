"""Public recovery from omitted facts on the federal 2026 projection."""

from inspect import signature

import pytest
from pydantic import ValidationError

import tenforty as tf
from tenforty.federal.projection import _prepare_projection, _year
from tenforty.federal.refusals import MISSING, OUTSIDE, PENDING, REFUSALS, public_errors
from tenforty.federal.runtime import BindingFailure, DevelopmentRefusalError

pytestmark = pytest.mark.requires_graph

JOINT = dict(filing_status="Married/Joint")
SPLIT_WAGES = dict(
    **JOINT, filer_social_security_wages=0, spouse_social_security_wages=0
)
SPLIT = dict(**JOINT, filer_self_employment_income=500, spouse_self_employment_income=0)
SEPARATE = dict(filing_status="Married/Sep")
EIC = dict(output="federal_earned_income_credit", w2_income=10000)
PARENT = EIC | SEPARATE | dict(eitc_eligible=True, num_eitc_children=1)
QUESTIONS = {
    "apart_last_six_months": (PARENT, True),
    "separation_agreement_or_decree": (
        PARENT | dict(apart_last_six_months=False),
        False,
    ),
    "separate_homes_at_year_end": (
        PARENT | dict(apart_last_six_months=False, separation_agreement_or_decree=True),
        True,
    ),
    "filer_self_employment_income": (
        SPLIT_WAGES | dict(spouse_self_employment_income=500),
        0,
    ),
    "spouse_self_employment_income": (
        SPLIT_WAGES | dict(filer_self_employment_income=500),
        0,
    ),
    "filer_social_security_wages": (
        SPLIT | dict(w2_income=5000, spouse_social_security_wages=0),
        5000,
    ),
    "spouse_social_security_wages": (
        SPLIT | dict(w2_income=5000, filer_social_security_wages=5000),
        0,
    ),
    "taxable_pensions": (dict(pensions=1000), 0),
    "taxable_ira_distributions": (dict(ira_distributions=1000), 0),
    "pensions": (dict(taxable_pensions=1000), 1000),
    "ira_distributions": (dict(taxable_ira_distributions=1000), 1000),
    "lived_with_spouse": (SEPARATE | dict(social_security_benefits=1000), False),
    "qbi_is_sstb": (dict(w2_income=250000, self_employment_income=1500), False),
    "eitc_eligible": (EIC | dict(num_eitc_children=1), True),
    "num_eitc_children": (EIC | dict(eitc_eligible=True), 0),
}


def test_all_questions_are_public_arguments():
    """A new question requires an answerable public example."""
    assert {k for k, r in REFUSALS.items() if r.code == MISSING} == QUESTIONS.keys()
    assert QUESTIONS.keys() <= signature(tf.evaluate_return).parameters.keys()


@pytest.mark.parametrize("key", QUESTIONS)
def test_answer_resolves_refusal(key):
    """Exercise each omitted fact through the actual calculation routes."""
    inputs, answer = QUESTIONS[key]
    calls = (tf.marginal_rate, tf.marginal_rates)
    if "output" not in inputs:
        calls += (tf.evaluate_return, tf.evaluate_returns)
    for f in calls:
        assert key in signature(f).parameters
        with pytest.raises(tf.UnsupportedReturnError) as caught:
            f(year=2026, **inputs)
        error = caught.value
        assert (error.code, error.identifier) == (MISSING, key)
        assert error.identifier in str(error)
        assert f(year=2026, **inputs, **{error.identifier: answer}) is not None


@pytest.mark.parametrize(
    ("inputs", "key"),
    [
        (
            dict(wrt="w2_income", **SPLIT, spouse_social_security_wages=0),
            "filer_social_security_wages",
        ),
        (dict(wrt="social_security_benefits", **SEPARATE), "lived_with_spouse"),
    ],
)
def test_rate_only_question(inputs, key):
    """The point exists but a positive move needs a fact."""
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        tf.marginal_rate(2026, **inputs)
    assert (caught.value.code, caught.value.identifier) == (MISSING, key)
    assert (
        tf.marginal_rate(
            2026, **inputs, **{key: False if key == "lived_with_spouse" else 0}
        )
        is not None
    )


@pytest.mark.parametrize(
    ("inputs", "code", "key"),
    [
        (
            dict(w2_income=700000, state_and_local_taxes=1),
            PENDING,
            "standard_or_itemized",
        ),
        (
            dict(**SEPARATE, w2_income=10000, qualified_tips=1),
            PENDING,
            "qualified_tips",
        ),
        (
            dict(**SEPARATE, w2_income=10000, qualified_overtime=1),
            PENDING,
            "qualified_overtime",
        ),
        (
            dict(filer_claimable_as_dependent=True, schedule_1_income=1),
            OUTSIDE,
            "schedule_1_income",
        ),
        (
            dict(filer_claimable_as_dependent=True, social_security_benefits=1),
            OUTSIDE,
            "social_security_benefits",
        ),
        (
            dict(filer_claimable_as_dependent=True, incentive_stock_option_gains=1),
            OUTSIDE,
            "incentive_stock_option_gains",
        ),
        (dict(rental_income=-1250000), OUTSIDE, "rental_income"),
        (
            dict(**JOINT, filer_claimable_as_dependent=True),
            OUTSIDE,
            "filer_claimable_as_dependent",
        ),
        (
            dict(**JOINT, spouse_claimable_as_dependent=True),
            OUTSIDE,
            "spouse_claimable_as_dependent",
        ),
        (
            dict(filing_status="Widow(er)", filer_claimable_as_dependent=True),
            PENDING,
            "filer_claimable_as_dependent",
        ),
        (
            dict(filer_claimable_as_dependent=True, taxable_interest=2701),
            OUTSIDE,
            "filer_claimable_as_dependent",
        ),
        (
            dict(**EIC, eitc_eligible=True, num_eitc_children=1, schedule_1_income=1),
            OUTSIDE,
            "schedule_1_income",
        ),
    ],
)
def test_no_public_answer(inputs, code, key):
    """A limit or invalid input never asks the caller to supply a missing fact."""
    f = tf.marginal_rate if "output" in inputs else tf.evaluate_return
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        f(year=2026, **inputs)
    assert (caught.value.code, caught.value.identifier) == (code, key)


def test_question_in_mixed_batch():
    """Model validation must preserve the original row and public argument."""
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        tf.evaluate_returns(year=[2025, 2026], pensions=[0, 100], mode="zip")
    error = caught.value
    assert (error.code, error.identifier, error.details["row_index"]) == (
        MISSING,
        "taxable_pensions",
        1,
    )


@pytest.mark.parametrize(
    "inputs",
    [
        dict(pensions=1, taxable_pensions=2),
        dict(num_dependents=-1),
        dict(w2_income="invalid"),
        dict(num_ctc_dependents=1),
        dict(
            short_term_capital_gains=-1, collectibles_gain=1, long_term_capital_gains=2
        ),
    ],
)
def test_released_validation(inputs):
    """Retain model validation and the released unsupported special-gain code."""
    for f in (
        tf.evaluate_return,
        tf.evaluate_returns,
        tf.marginal_rate,
        tf.marginal_rates,
    ):
        for year in (2024, 2025, 2026):
            with pytest.raises(ValueError) as caught:
                f(year=year, **inputs)
            if "collectibles_gain" in inputs:
                assert isinstance(caught.value, tf.UnsupportedInputError)
                assert caught.value.code == "special_rate_gain_with_loss"
            else:
                assert isinstance(caught.value, ValidationError)
                if year == 2026 and f is tf.evaluate_returns:
                    assert caught.value.code == caught.value.errors()[0]["type"]
                    assert caught.value.details == {"row_index": 0}
                else:
                    assert caught.value.code == "invalid_input"


@pytest.mark.parametrize(
    "inputs,key",
    [
        (dict(w2_income=True), "w2_income"),
        (dict(qbi_is_sstb=1), "qbi_is_sstb"),
        (dict(qualified_tips=10, w2_income=1), "w2_income"),
    ],
)
def test_invalid_preview_value(inputs, key):
    """Stricter preview constraints still give an ordinary validation error."""
    with pytest.raises(ValueError, match=key) as caught:
        tf.evaluate_return(2026, **inputs)
    assert not isinstance(caught.value, tf.UnsupportedReturnError)


@pytest.mark.parametrize("stage", ["prepare", "load", "evaluate"])
def test_internal_failure_is_not_a_scope_decision(stage):
    """Missing artifacts and failed graph operations have no public tax remedy."""
    with pytest.raises(tf.GraphRuntimeError) as caught, public_errors():
        error = BindingFailure if stage == "prepare" else DevelopmentRefusalError
        raise error("broken graph", stage=stage, field="manifest")
    assert caught.value.code == "federal_graph_failure"
    assert caught.value.stage == stage


def test_public_guard_reachability():
    """Partition every guard by the ordinary projection's bindings and exceptions."""
    guards = set(_year().coverage["require_zero"])
    reachable = {
        "us_form_8995_Over",
        "us_schedule_a_Over",
    }
    inert = {
        "us_form_2441_Benefits",
        "us_form_8889_Invalid",
        "us_form_8889_Excess",
        "us_form_8812_Mismatch",
    }
    se = {g for g in guards if g.startswith("se_scope_")}
    for inputs in (
        {},
        dict(self_employment_income=1500, num_dependents=1, w2_income=60000),
    ):
        prepared = _prepare_projection(2026, **inputs)[2]
        remaining = guards - set(prepared.allow_nonzero)
        assert remaining == reachable | inert | (set() if inputs else se)
        raw = prepared.node_inputs
        assert raw["us_form_8812_AutoLimit"] == 1
        assert not any(
            value
            for k, value in raw.items()
            if k.startswith(("us_form_2441_", "us_form_8889_"))
        )
        if not inputs:
            assert not any(
                raw[k]
                for k in (
                    "us_schedule_1_FirstBusiness",
                    "us_schedule_1_SecondBusiness",
                    "se_scope_Supplied",
                )
            )


def test_guide_names_refusal_codes():
    """The API guide and written guidance distinguish questions from limits."""
    guide = tf.guide(year=2026)
    for code in (MISSING, PENDING, OUTSIDE):
        assert any(text.startswith(code) for text in guide.limitations)


@pytest.mark.parametrize("year", [2025, 2026])
@pytest.mark.parametrize("policy", ["raise", "warn", "ignore"])
def test_graph_error_policies(year, policy):
    """Compare each policy with the same year's default for supported returns."""
    args = dict(year=year, backend="graph", state="WA", w2_income=45000)
    assert tf.evaluate_return(**args, on_error=policy) == tf.evaluate_return(**args)
    for mode in ("zip", "cross"):
        batch = args | dict(w2_income=[45000, 60000], mode=mode)
        assert tf.evaluate_returns(**batch, on_error=policy).equals(
            tf.evaluate_returns(**batch)
        )


@pytest.mark.parametrize("policy", ["raise", "warn", "ignore"])
def test_batch_support_refusal_precedes_computation(policy):
    """An unsupported separate-filer row stops the batch under every policy."""
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        tf.evaluate_returns(
            year=2026,
            mode="zip",
            filing_status="Married/Sep",
            w2_income=[10000, 10000],
            qualified_tips=[0, 1],
            on_error=policy,
        )
    assert caught.value.code == PENDING
    assert caught.value.identifier == "qualified_tips"
    assert caught.value.details["row_index"] == 1


@pytest.mark.parametrize("call", [tf.evaluate_return, tf.evaluate_returns])
def test_invalid_graph_policy(call):
    """The no-op policies still go through the released validator."""
    with pytest.raises(ValueError, match="on_error"):
        call(year=2026, on_error="invalid")


def test_backend_income_solve_scope():
    """Direct graph dispatch lacks the public caller's omission information."""
    from tenforty.backends.graph import GraphBackend
    from tenforty.models import TaxReturnInput

    with pytest.raises(tf.UnsupportedReturnError) as caught:
        GraphBackend().solve(
            TaxReturnInput(year=2026), "federal_total_tax", 1000, "w2_income"
        )
    assert (caught.value.code, caught.value.identifier) == (OUTSIDE, "solve_for_income")

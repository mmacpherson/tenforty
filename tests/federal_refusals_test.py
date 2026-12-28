"""Public recovery from omitted facts on the federal 2026 projection."""

from inspect import signature

import pytest

import tenforty as tf
from tenforty.federal.refusals import MISSING, OUTSIDE, PENDING, REFUSALS

pytestmark = pytest.mark.requires_graph

JOINT = dict(filing_status="Married/Joint")
SPLIT_WAGES = dict(
    **JOINT, filer_social_security_wages=0, spouse_social_security_wages=0
)
SPLIT = dict(**JOINT, filer_self_employment_income=500, spouse_self_employment_income=0)
SEPARATE = dict(filing_status="Married/Sep")
EIC = dict(output="federal_earned_income_credit", w2_income=10000)
QUESTIONS = {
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
        (dict(wrt="pensions"), "taxable_pensions"),
        (dict(wrt="ira_distributions"), "taxable_ira_distributions"),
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
        (dict(**SEPARATE, w2_income=700000), PENDING, "filing_status"),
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
            OUTSIDE,
            "filer_claimable_as_dependent",
        ),
        (
            dict(filer_claimable_as_dependent=True, taxable_interest=2701),
            OUTSIDE,
            "filer_claimable_as_dependent",
        ),
        (dict(pensions=1, taxable_pensions=2), OUTSIDE, "taxable_pensions"),
        (dict(qbi_is_sstb=1), OUTSIDE, "qbi_is_sstb"),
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

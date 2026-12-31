"""Check that discovery, validation and result explanations agree in Python."""

import pytest

import tenforty as tf

pytestmark = pytest.mark.requires_graph


def test_questions_cover_supported_inputs():
    """Make questions usable without knowing graph node names."""
    guide = tf.guide(year=2026)
    assert all(q.prompt.endswith("?") for q in guide.questions)
    assert {"year", "filing_status"} == set(guide.required_inputs)
    assert {
        "qbi_is_sstb",
        "lived_with_spouse",
        "taxable_ira_distributions",
        "taxable_pensions",
        "num_eitc_children",
        "eitc_eligible",
        "apart_last_six_months",
        "separation_agreement_or_decree",
        "separate_homes_at_year_end",
    } <= set(guide.conditional_inputs)
    fields = guide.required_inputs + guide.conditional_inputs + guide.optional_inputs
    assert len(fields) == len(set(fields))
    assert set(fields) == {key for q in guide.questions for key in q.inputs}
    assert set(fields).isdisjoint(
        {"dependent_exemptions", "state_adjustment", "state_facts"}
    )


@pytest.mark.parametrize("year", [2025, 2026])
def test_numpy_arguments(year):
    """Accept scalars obtained from numeric columns on both graph routes."""
    np = pytest.importorskip("numpy")
    plain = dict(year=year, num_dependents=1, w2_income=60000, filer_blind=True)
    numeric = dict(
        year=np.int64(year),
        num_dependents=np.int64(1),
        w2_income=np.float32(60000),
        filer_blind=np.bool_(True),
    )
    assert tf.evaluate_return(**numeric) == tf.evaluate_return(**plain)
    assert tf.evaluate_returns(**numeric).equals(tf.evaluate_returns(**plain))
    assert tf.marginal_rates(**numeric, with_assumptions=True) == tf.marginal_rates(
        **plain, with_assumptions=True
    )


def test_missing_direction():
    """Identify the keyword that needs correcting."""
    with pytest.raises(tf.GraphDirectionalError) as error:
        tf.marginal_rate(year=2026, w2_income=60000, wrt="bogus")
    assert error.value.identifier == "wrt"
    assert "bogus" in str(error.value)


@pytest.mark.parametrize(
    "key",
    [
        "self_employment_income",
        "filer_self_employment_income",
        "spouse_self_employment_income",
    ],
)
def test_large_loss_identifies_the_supplied_argument(key):
    """Keep the aggregate name even though the calculation assigns a single owner."""
    args = dict(
        year=2026, filing_status="Married/Joint", w2_income=1000000, qbi_is_sstb=False
    )
    if key != "self_employment_income":
        args.update(
            filer_self_employment_income=0,
            spouse_self_employment_income=0,
            filer_social_security_wages=0,
            spouse_social_security_wages=0,
        )
    with pytest.raises(tf.UnsupportedReturnError) as error:
        tf.evaluate_return(**(args | {key: -520000}))
    assert error.value.identifier == key
    assert error.value.code == "federal_out_of_scope"


@pytest.mark.parametrize("state", [None, "TX"])
def test_state_exemption_amount(state):
    """A supplied state exemption amount must not be ignored."""
    for call in (tf.evaluate_return, tf.evaluate_returns):
        with pytest.raises(tf.UnsupportedReturnError) as error:
            call(year=2026, state=state, dependent_exemptions=5000)
        assert error.value.identifier == "dependent_exemptions"
        assert error.value.code == "federal_out_of_scope"


@pytest.mark.parametrize(
    "amounts",
    [
        dict(state_and_local_taxes=10000),
        dict(itemized_deductions=30000),
        dict(federal_itemized=tf.FederalItemized(regular_tax=20000, amt=15000)),
    ],
)
def test_standard_explains_unused_amounts(amounts):
    """A standard election can avoid the pending section 68 calculation."""
    args = dict(year=2026, w2_income=900000, standard_or_itemized="Standard")
    key = "federal.form_1040.line_12e.itemized_amounts_unused"
    base = tf.evaluate_return(**args)
    result = tf.evaluate_return(**args, **amounts)
    assert base.total_tax == result.total_tax
    assert [r.id for r in result.assumptions if r.id == key] == [key]
    for other in (base, tf.evaluate_return(year=2026, w2_income=60000, **amounts)):
        assert all(r.id != key for r in other.assumptions)


def test_tax_table_step_guidance():
    """A step explains the alternative and the default keeps both sides."""
    with pytest.raises(tf.GraphSolverError) as error:
        tf.solve_for_income(5000, year=2026)
    assert error.value.code == "bracket_exhausted"
    assert "on_step='closer'" in str(error.value)
    assert "Tax Table" in str(error.value)
    assert len(error.value.details["neighbours"]) == 2

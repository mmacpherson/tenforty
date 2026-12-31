"""Structural tests of disclosure selection, independent of dollar expectations."""

import json

import pytest

import tenforty as tf


def _records(**kw):
    result = tf.evaluate_return(**kw)
    frame = tf.evaluate_returns(mode="zip", **kw)
    assert [json.loads(s) for s in frame["assumptions"][0]] == [
        r.model_dump() for r in result.assumptions
    ]
    return {r.id: r.text for r in result.assumptions}


@pytest.mark.parametrize("year", [2024, 2025, 2026])
@pytest.mark.parametrize("status", ["Single", "Married/Joint"])
def test_rule_11_january_boundary(year, status):
    """Pub 596 Rule 11 and Pub 501 age tests overlap on a single date."""
    key = "federal.schedule_eic.rule_11.january_1_birth"
    joint = status == "Married/Joint"
    case = dict(
        year=year,
        filing_status=status,
        w2_income=10000,
        num_eitc_children=0,
        eitc_eligible=True,
    )
    assert key not in _records(**case, filer_65_or_older=joint)
    if joint:
        assert key not in _records(**case, spouse_65_or_older=True)
    case.update(filer_65_or_older=True, spouse_65_or_older=joint)
    text = _records(**case)[key]
    assert f"January 1, {year - 64}" in text and "eitc_eligible=False" in text
    assert key not in _records(**(case | dict(num_eitc_children=1)))
    assert key not in _records(**(case | dict(w2_income=80000)))
    assert key not in _records(**(case | dict(eitc_eligible=False)))


@pytest.mark.parametrize("year", [2024, 2025])
def test_business_zero_assumptions(year):
    """Check both omissions, explicit zero and a nonbinding wage limit."""
    key = "federal.form_8995a.wages_or_property_omitted"
    case = dict(year=year, self_employment_income=500000, qbi_is_sstb=False)
    assert key in _records(**case)
    assert key in _records(**case, qbi_ubia=0)
    assert key not in _records(**case, qbi_w2_wages=0, qbi_ubia=0)
    assert key not in _records(**case, qbi_w2_wages=250000)
    assert key not in _records(**(case | dict(self_employment_income=10000)))


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "field", ["ira_distributions", "pensions", "unemployment_compensation"]
)
def test_claimable_retirement(year, field):
    """Only the taxable amount counts toward the unearned income screen."""
    kw = dict(year=year, filer_claimable_as_dependent=True)
    kw[field] = 5000
    if field != "unemployment_compensation":
        kw["taxable_" + field] = 0
        assert "federal.form_8615.not_applied" not in _records(**kw)
        kw["taxable_" + field] = 5000
    assert "federal.form_8615.not_applied" in _records(**kw)


@pytest.mark.parametrize("year", [2024, 2025])
def test_dividend_answers(year):
    """Ordinary dividends include qualified dividends, with the original answer preserved."""
    case = dict(year=year, w2_income=60000, ordinary_dividends=2000)
    key = "federal.form_1040.line_3a.none_qualified"
    lifted = "federal.form_1040.line_3b.includes_qualified"
    assert key in _records(**case)
    assert key not in _records(**case, qualified_dividends=0)
    assert lifted in _records(**case, qualified_dividends=3000)
    assert lifted not in _records(**case, qualified_dividends=2000)


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "state,key",
    [
        ("OH", "oh.local_income_tax"),
        ("PA", "pa.local_earned_income_tax"),
        ("IN", "in.it40.schedule_5.line_6.earned_income_credit"),
        ("MA", "ma.form_1.line_46.child_and_family_credit"),
        ("NY", "ny.it201.line_63.empire_state_child_credit"),
        ("NJ", "nj.nj1040.line_65.child_tax_credit"),
    ],
)
def test_state_notices(year, state, key):
    """Disclose possible local taxes and refundable credits outside each state total."""
    kw = dict(
        year=year,
        state=state,
        w2_income=15000,
        num_dependents=1,
        eitc_eligible=True,
        num_eitc_children=1,
    )
    if state == "IN":
        kw.update(
            state_facts=tf.state_facts.IN(
                county_code=49,
                additional_exemption_children=0,
                first_time_additional_exemption_children=0,
            )
        )
    records = _records(**kw)
    assert key in records
    if state == "PA":
        assert ("pa.pa40.working_pennsylvanians_tax_credit" in records) == (
            year == 2025
        )
    kw.update(w2_income=0, num_dependents=0, eitc_eligible=False, num_eitc_children=0)
    assert key not in _records(**kw)


@pytest.mark.parametrize("year", [2024, 2025])
def test_income_and_age_limits(year):
    """Screen the state-specific limits and the Oregon payment year."""
    base = dict(year=year, w2_income=240000, num_dependents=1)
    assert "nj.nj1040.line_65.child_tax_credit" not in _records(state="NJ", **base)
    assert "ny.it201.line_63.empire_state_child_credit" not in _records(
        state="NY", **base
    )
    assert ("or.form_or40.line_32.kicker" in _records(state="OR", **base)) == (
        year == 2025
    )
    for state, key in [
        ("NJ", "nj.nj1040.line_65.child_tax_credit"),
        ("MA", "ma.form_1.line_46.child_and_family_credit"),
    ]:
        assert key not in _records(
            state=state,
            year=year,
            filing_status="Married/Sep",
            num_dependents=1,
            w2_income=25000,
        )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "case,key",
    [
        (dict(rental_income=-1000), "schedule_e.line_26.allowed_loss"),
        (dict(schedule_1_income=-1000), "schedule_1.line_8z.allowed_loss"),
        (
            dict(self_employment_income=200000, qbi_is_sstb=False),
            "schedule_se.line_8a.capped_wages",
        ),
        (
            dict(self_employment_income=200000, qbi_is_sstb=False),
            "form_8960.line_4.active_business",
        ),
        (
            dict(pensions=10000, taxable_pensions=10000),
            "form_8960.line_3.qualified_pension",
        ),
        (dict(rental_income=10000), "schedule_e.line_26.passive_rental"),
        (
            dict(tax_exempt_interest=200000),
            "form_6251.line_2g.no_private_activity_bonds",
        ),
    ],
)
def test_line_triggers(year, case, key):
    """Check material exposures with an ordinary wage-only control."""
    baseline = dict(year=year, w2_income=300000)
    assert "federal." + key in _records(**baseline, **case)
    assert "federal." + key not in _records(**baseline)


def test_schedule_1a_and_unknown_credit():
    """Use the selected deduction and leave barred claims at zero."""
    base = dict(year=2025, w2_income=50000, qualified_tips=5000)
    key = "federal.schedule_1a.line_44.eligible_amounts"
    assert key in _records(**base)
    separate = _records(**base, filing_status="Married/Sep")
    assert key not in separate
    assert "federal.schedule_1a.separate_filer" in separate
    child = dict(year=2025, num_dependents=1)
    unknown = "federal.schedule_eic.undetermined"
    assert unknown in _records(**child, w2_income=15000)
    assert unknown not in _records(**child, w2_income=100000)


def test_empire_state_phaseout_rounding():
    """IT-213-I, 2024 Worksheet A rounds up, 2025 line 6 rounds down."""
    key = "ny.it201.line_63.empire_state_child_credit"
    args = dict(state="NY", num_dependents=1)
    assert key in _records(**args, year=2024, w2_income=94000)
    assert key not in _records(**args, year=2024, w2_income=94001)
    assert key in _records(**args, year=2025, w2_income=135999)
    assert key not in _records(**args, year=2025, w2_income=136000)


@pytest.mark.parametrize("year", [2024, 2025])
def test_niit_limits(year):
    """Form 8960 line 16 cannot exceed excess income or fall below zero."""
    key = "federal.schedule_e.line_26.passive_rental"
    base = dict(year=year, w2_income=300000, rental_income=-10000)
    assert key not in _records(**base)
    assert key in _records(**base, taxable_interest=5000)
    pension = dict(year=year, w2_income=205000, pensions=1000, taxable_pensions=1000)
    assert "federal.form_8960.line_3.qualified_pension" not in _records(
        **pension, rental_income=-5000
    )


@pytest.mark.parametrize("year", [2024, 2025, 2026])
@pytest.mark.parametrize("explicit", [False, True])
def test_limits_through_rates(year, explicit):
    """Supply both zeros to distinguish caller facts from a binding assumption."""
    case = dict(year=year, self_employment_income=500000, qbi_is_sstb=False)
    if explicit:
        case.update(qbi_w2_wages=0, qbi_ubia=0)
    key = "federal.form_8995a.wages_or_property_omitted"
    assert (key in _records(**case)) is not explicit
    for fn in (tf.marginal_rate, tf.marginal_rates):
        assert (
            key in {r.id for r in fn(**case, with_assumptions=True).assumptions}
        ) is not explicit


@pytest.mark.parametrize(
    "case,record",
    [
        (
            dict(w2_income=50000, filing_status="Head_of_House"),
            "form_1040.filing_status.head_of_household",
        ),
        (
            dict(w2_income=50000, filing_status="Widow(er)"),
            "form_1040.filing_status.surviving_spouse",
        ),
        (
            dict(w2_income=50000, schedule_1_income=-500),
            "schedule_1.line_8z.allowed_loss",
        ),
        (
            dict(w2_income=50000, qualified_dividends=3000),
            "form_1040.line_3b.includes_qualified",
        ),
        (
            dict(w2_income=300000, pensions=10000, taxable_pensions=9000),
            "form_8960.line_3.qualified_pension",
        ),
        (
            dict(w2_income=300000, tax_exempt_interest=300000),
            "form_6251.line_2g.no_private_activity_bonds",
        ),
        (
            dict(w2_income=15000, num_dependents=1),
            "form_1040.line_27a.missing_eligibility_or_count",
        ),
    ],
)
def test_2026_record_selection(case, record):
    """Show each conditional record and check its absence on a plain return."""
    key = "federal." + record
    assert key in _records(year=2026, **case)
    assert key not in _records(year=2026, w2_income=50000)


def test_2026_separate_parent_missing_eligibility():
    """An unanswered credit gets a single question only where it can matter."""
    case = dict(year=2026, filing_status="Married/Sep", num_dependents=1)
    key = "federal.schedule_eic.separate_parent"
    assert "eitc_eligible" in _records(w2_income=15000, **case)[key]
    assert key not in _records(w2_income=150000, **case)

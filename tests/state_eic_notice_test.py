"""Structural tests for refundable credits outside the reported state tax."""

import pytest

import tenforty as tf

pytestmark = pytest.mark.requires_graph


def _options(year, state):
    kw = dict(year=year, state=state, backend="graph", allow_unvalidated=True)
    if state == "IA" and year == 2025:
        kw["state_facts"] = tf.state_facts.IA(county=77, district=1737, treasury=0)
    return kw


def _notices(records, state):
    return [r for r in records if r.state == state and "earned_income_credit" in r.id]


@pytest.mark.parametrize("state", "CA IL MA MI NJ NY OR ME IA".split())
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "eligible,count,expected",
    [
        (True, 1, "not_subtracted"),
        (None, None, "undetermined"),
        (True, None, "undetermined"),
        (None, 0, None),
        (False, None, None),
    ],
)
def test_refundable_eic_notice_in_single_and_batch(
    state, year, eligible, count, expected
):
    """Disclose only the applicable credit and preserve the federal answer."""
    args = dict(
        **_options(year, state),
        filing_status="Head_of_House",
        num_dependents=1,
        eitc_eligible=eligible,
        num_eitc_children=count,
    )
    wages = [20_000, 120_000]
    batch = tf.evaluate_returns(**args, w2_income=wages)
    for amount, encoded in zip(wages, batch["assumptions"].to_list(), strict=True):
        scalar = tf.evaluate_return(**args, w2_income=amount)
        records = _notices(scalar.assumptions, state)
        assert _notices([tf.Assumption.from_json(s) for s in encoded], state) == records
        # Maine already discloses on stated eligibility, even above phaseout.
        wanted = expected if amount == 20_000 or (state == "ME" and eligible) else None
        if state == "ME" and eligible:
            wanted = "not_subtracted"
        if state == "IL" and eligible is False and count is None and amount == 20_000:
            wanted = "not_subtracted"
        assert len(records) == int(wanted is not None)
        if wanted == "not_subtracted" and state == "IA" and year == 2025:
            assert records[0].id == "ia.ia_1040.line_25.earned_income_credit_refundable"
        elif wanted:
            assert records[0].value == wanted
        if wanted == "undetermined":
            assert scalar.federal_earned_income_credit is None
            assert (
                "eitc_eligible" in records[0].text
                and "num_eitc_children" in records[0].text
            )
        elif eligible is False:
            assert scalar.federal_earned_income_credit == 0


@pytest.mark.parametrize("state", "CA IL MA MI NJ NY OR ME IA".split())
@pytest.mark.parametrize("year", [2024, 2025])
def test_no_open_credit_notice_without_dependents_or_possible_credit(state, year):
    """A missing answer alone does not make a credit possible."""
    for facts in (
        dict(w2_income=10000),
        dict(w2_income=0, num_dependents=1),
        dict(w2_income=20000, num_dependents=1, taxable_interest=15000),
    ):
        result = tf.evaluate_return(**_options(year, state), **facts)
        assert bool(_notices(result.assumptions, state)) == (
            state == "IL" and facts == dict(w2_income=10000)
        )


@pytest.mark.parametrize(
    "year,limit,investment", [(2024, 31951, 4674), (2025, 32901, 4814)]
)
def test_california_limits(year, limit, investment):
    """FTB 3514 Steps 1 and 2 can rule out a credit despite positive federal EIC."""
    for wages, interest in [(limit, 0), (15000, investment + 1)]:
        result = tf.evaluate_return(
            year=year,
            state="CA",
            w2_income=wages,
            taxable_interest=interest,
            eitc_eligible=True,
            num_eitc_children=2,
        )
        assert result.federal_earned_income_credit > 0
        assert not _notices(result.assumptions, "CA")


@pytest.mark.parametrize("year", [2024, 2025])
def test_ny_household_offset_limited_to_tax(year):
    """IT-215 Worksheet B caps the household offset at available tax."""
    for wages, expected in [(1000, True), (18200, False)]:
        result = tf.evaluate_return(
            year=year,
            state="NY",
            w2_income=wages,
            eitc_eligible=True,
            num_eitc_children=0,
        )
        assert result.federal_earned_income_credit > 0
        assert bool(_notices(result.assumptions, "NY")) == expected


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("count", [None, 0, 1, 2, 3, 4])
@pytest.mark.parametrize("wages", [0, 38514, 120000])
def test_maine_preserves_every_stated_eligibility_notice(year, count, wages):
    """The released Maine trigger is eligibility alone, including unanswered counts."""
    answer = tf.evaluate_return(
        **_options(year, "ME"),
        filing_status="Married/Joint",
        w2_income=wages,
        eitc_eligible=True,
        num_eitc_children=count,
    )
    (notice,) = _notices(answer.assumptions, "ME")
    assert notice.id == tf.state_facts.ME_EARNED_INCOME_CREDIT_ID
    assert notice.value == "not_subtracted"


@pytest.mark.parametrize("state", "CA IL MA MI NJ NY OR IA".split())
@pytest.mark.parametrize("year", [2024, 2025])
def test_unknown_count_can_allow_a_credit_without_dependents(year, state):
    """The childless column has phased out, but other columns remain possible."""
    for wages, expected in [(30000, True), (120000, False)]:
        result = tf.evaluate_return(
            **_options(year, state), w2_income=wages, eitc_eligible=True
        )
        assert result.federal_earned_income_credit == (None if wages == 30000 else 0)
        assert bool(_notices(result.assumptions, state)) == expected


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("eligible", [None, False, True])
@pytest.mark.parametrize("senior", [True, False])
def test_illinois_no_child_column(year, eligible, senior):
    """The federal eligibility answer cannot settle the broader Illinois age rule."""
    args = dict(
        year=year,
        state="IL",
        filer_65_or_older=senior,
        num_eitc_children=0,
        eitc_eligible=eligible,
    )
    if eligible and senior:
        # January 1 is in both age ranges.
        assert tf.evaluate_return(**args, w2_income=10000).federal_earned_income_credit
    frame = tf.evaluate_returns(**args, w2_income=[10000, 30000])
    for index, wages in enumerate((10000, 30000)):
        result = tf.evaluate_return(**args, w2_income=wages)
        notices = _notices(result.assumptions, "IL")
        assert notices == _notices(
            [tf.Assumption.from_json(a) for a in frame["assumptions"][index]], "IL"
        )
        assert bool(notices) == (index == 0)
        if notices:
            assert "18 to 24" in notices[0].text and "65 or older" in notices[0].text
            assert "ITIN" in notices[0].text


@pytest.mark.parametrize("year,investment", [(2024, 11600), (2025, 11950)])
@pytest.mark.parametrize("eligible", [None, False, True])
def test_illinois_child_and_investment_screen(year, investment, eligible):
    """Schedule IL-E/EITC, Step 4, and instructions p. 5, question 3."""
    case = dict(
        year=year,
        state="IL",
        w2_income=13000,
        num_eitc_children=1,
        eitc_eligible=eligible,
    )
    for dependents in (0, 1):
        for interest in (investment, investment + 1):
            result = tf.evaluate_return(
                **case, num_dependents=dependents, taxable_interest=interest
            )
            notices = _notices(result.assumptions, "IL")
            assert bool(notices) == (interest == investment)
            if notices:
                assert "ITIN" in notices[0].text
                assert ("Child Tax Credit" in notices[0].text) == bool(dependents)


@pytest.mark.parametrize("year", [2024, 2025])
def test_illinois_separate_parent_and_dependent(year):
    """A possible ITIN does not override the remaining federal tests."""
    case = dict(year=year, state="IL", w2_income=10000, eitc_eligible=False)
    assert not _notices(
        tf.evaluate_return(**case, filer_claimable_as_dependent=True).assumptions, "IL"
    )
    case["filing_status"] = "Married/Sep"
    for children, apart, expected in [
        (0, True, False),
        (1, True, True),
        (1, False, False),
    ]:
        result = tf.evaluate_return(
            **case,
            num_eitc_children=children,
            apart_last_six_months=apart,
            separation_agreement_or_decree=False,
        )
        records = _notices(result.assumptions, "IL")
        assert bool(records) == expected
        if expected:
            assert "separated-spouse" in records[0].text


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("status", ["Head_of_House", "Married/Sep"])
@pytest.mark.parametrize("eligible", [False, None])
def test_illinois_itin_family_without_a_child_count(year, status, eligible):
    """A federal No can reflect an ITIN even with no child count supplied."""
    args = dict(
        year=year,
        state="IL",
        filing_status=status,
        num_dependents=2,
        eitc_eligible=eligible,
    )
    result = tf.evaluate_return(**args, w2_income=30_000)
    [notice] = _notices(result.assumptions, "IL")
    assert "ITIN" in notice.text and "Child Tax Credit" in notice.text
    if status == "Married/Sep":
        assert "separated-spouse" in notice.text
    explicit = tf.evaluate_return(**args, w2_income=30_000, num_eitc_children=0)
    assert not _notices(explicit.assumptions, "IL")

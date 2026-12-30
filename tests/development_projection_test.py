"""Exercise the scalar contract on the federal-only graph."""

import csv
from collections import Counter
from inspect import signature
from pathlib import Path

import pytest
from pydantic import ValidationError

from scripts.generate_federal_preview import MARKER as MANIFEST_MARKER
from scripts.generate_federal_preview import PAGE
from tenforty import UnsupportedReturnError, evaluate_return, state_facts
from tenforty import evaluate_return as project_2026
from tenforty.federal.projection import _prepare_projection, _year
from tenforty.models import InterpretedTaxReturn
from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.development_preparation import _result
from tests.fixtures.projection_outputs import STATE_DEFAULTS
from tests.fixtures.projection_policy import MARKER, RULES, Estimate, render
from tests.fixtures.projection_replay import _cell, _request, replay


def test_public_signature_and_omission_table():
    """Each argument belongs to one decision, including nullable and keyword-only ones."""
    public = signature(evaluate_return)
    assert signature(project_2026) == public
    assert Counter(
        k for rule in RULES.values() for k in rule.parameters.split()
    ) == Counter(public.parameters.keys())
    assert {k for k, r in RULES.items() if r.decided} == {
        "charity",
        "components",
        "participation",
        "elections",
        "claim",
        "business",
        "rent",
    }
    text = PAGE.read_text(encoding="utf-8")
    assert text.count(MARKER) == 1
    assert text[text.index(MARKER) : text.index(MANIFEST_MARKER)] == render(public), (
        "Run python -m tests.fixtures.projection_policy"
    )


def test_no_attestations_or_private_parameters():
    """Extra household facts stay outside the scalar contract."""
    with pytest.raises(RuntimeError, match="NewUnverifiedFact"):
        Estimate().account(["NewUnverifiedFact"])
    for key in (
        "confirmations",
        "filer_birth",
        "spouse_birth",
        "owners",
        "shared_last_six_months",
        "facts",
    ):
        with pytest.raises(TypeError, match=key):
            project_2026(2026, **{key: True})
    with pytest.raises(ValidationError):
        evaluate_return(2027, backend="graph")


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("inputs", "field"),
    [
        ({"year": 2026, "ira_distributions": 1000}, "taxable_ira_distributions"),
        ({"year": 2026, "pensions": 1000}, "taxable_pensions"),
        (
            {
                "year": 2026,
                "filing_status": "Married/Sep",
                "social_security_benefits": 1,
            },
            "lived_with_spouse",
        ),
        (
            {"year": 2026, "w2_income": 250_000, "self_employment_income": 10000},
            "qbi_is_sstb",
        ),
        (
            {
                "year": 2026,
                "filing_status": "Married/Joint",
                "spouse_claimable_as_dependent": True,
            },
            "spouse_claimable_as_dependent",
        ),
        (
            {
                "year": 2026,
                "filing_status": "Widow(er)",
                "filer_claimable_as_dependent": True,
            },
            "filer_claimable_as_dependent",
        ),
        (
            {
                "year": 2026,
                "filer_claimable_as_dependent": True,
                "taxable_interest": 2701,
            },
            "filer_claimable_as_dependent",
        ),
    ],
)
def test_named_refusals(inputs, field):
    """A rejected estimate names the input or missing fact."""
    with pytest.raises(UnsupportedReturnError) as exc:
        project_2026(**inputs)
    assert exc.value.identifier == field


@pytest.mark.requires_graph
def test_counts_and_eligibility():
    """Keep omitted, explicit false and zero distinct without a birth date."""
    args = dict(year=2026, w2_income=25000, num_dependents=1)
    omitted = project_2026(**args)
    explicit = project_2026(**args, num_ctc_dependents=1)
    other = project_2026(**args, num_ctc_dependents=0)
    assert (
        omitted.federal_child_tax_credit
        == explicit.federal_child_tax_credit
        > other.federal_child_tax_credit
    )
    assert state_facts.CTC_QUALIFYING_CHILDREN_ID in {a.id for a in omitted.assumptions}
    assert state_facts.CTC_QUALIFYING_CHILDREN_ID not in {
        a.id for a in other.assumptions
    }
    assert omitted.federal_earned_income_credit is None
    assert project_2026(**args, eitc_eligible=False).federal_earned_income_credit == 0
    assert project_2026(**args, eitc_eligible=True).federal_earned_income_credit is None
    assert (
        project_2026(
            **args, eitc_eligible=True, num_eitc_children=1
        ).federal_earned_income_credit
        > 0
    )
    for count in (0, 2):
        fields = dict(eitc_eligible=True, num_eitc_children=count)
        unlinked = project_2026(**args, **fields)
        assert unlinked.federal_earned_income_credit is not None
        assert unlinked.total_tax == omitted.total_tax
        assert (
            evaluate_return(
                **(args | fields | dict(year=2025, backend="graph"))
            ).federal_earned_income_credit
            is not None
        )


def _other_income_rows():
    root = Path(__file__).parent / "fixtures/family-credits-2026"
    for group, field in (
        ("gaps", "in_o8z"),
        ("payroll", "other_income_s1_8z_nonearned"),
    ):
        with (root / group / "cases.csv").open(encoding="utf-8") as stream:
            for n, row in enumerate(csv.DictReader(stream), 1):
                if row[field] and float(row[field]):
                    yield pytest.param(
                        "family-credits/" + group, row, id=f"provisional-{group}-{n}"
                    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("group,row", list(_other_income_rows()))
def test_other_income_credit_lines(group, row):
    """P2.4 and payroll give determined income tax even with unknown EIC earnings."""
    args, missing = _request(group, row)
    assert missing is None
    _, estimate, prepared = _prepare_projection(**args)
    assert estimate.eic is None
    assert "other_earnings" in estimate.used
    worksheet = _result(_year(), prepared)
    assert worksheet.federal_child_tax_credit == _cell(row, "19")
    assert worksheet.total_tax == _cell(row, "24a")
    assert worksheet.federal_earned_income_credit is None
    result = project_2026(**args)
    assert result.federal_child_tax_credit == _cell(row, "19")
    assert result.total_tax == _cell(row, "24a")
    assert result.federal_earned_income_credit is None
    assert "federal.form_1040.line_27a.unclassified_earnings" in {
        a.id for a in result.assumptions
    }
    if args["filing_status"] == "Married/Joint":
        assert "federal.form_8995.line_16.material_participation" in {
            a.id for a in result.assumptions
        }


@pytest.mark.requires_graph
def test_material_participation_estimate():
    """The active case has an independent minimum. Its passive twin is outside scope."""
    from tests.active_business_2026_test import MINIMUM

    active, passive = MINIMUM[-2:]
    assert active["case_id"] == "3n-S-W60000-F1500-MP"
    args, missing = _request("active-business/minimum", active)
    assert not missing
    result = project_2026(**args)
    assert result.federal_qbi_deduction == _cell(active, "13b")
    assert result.total_tax == _cell(active, "24a")
    record = next(
        a
        for a in result.assumptions
        if a.id == "federal.form_8995.line_16.material_participation"
    )
    assert record.value == "estimate" and "materially participating" in record.text
    assert (
        _request("active-business/minimum", passive)[1] == "explicit nonparticipation"
    )


@pytest.mark.requires_graph
def test_scenario_records_follow_relevant_facts():
    """Disclose the actual deduction choice and modeled benefit or investment treatment."""

    def records(**kw):
        return {a.id for a in project_2026(2026, w2_income=80000, **kw).assumptions}

    wage = records()
    assert "federal.form_1040.line_12f.no_charity" in wage
    assert not wage.intersection(
        {
            "federal.form_8995.line_16.material_participation",
            "federal.form_1040.line_6b.current_year_benefits",
            "federal.schedule_a.line_18.component_limits",
        }
    )
    itemized = records(itemized_deductions=25000)
    assert (
        "federal.schedule_a.line_18.component_limits" in itemized
        and "federal.form_1040.line_12f.no_charity" not in itemized
    )
    assert "federal.form_1040.line_6b.current_year_benefits" in records(
        social_security_benefits=10000
    )
    assert "federal.schedule_d.line_16.equal_amt_basis" in records(
        long_term_capital_gains=3000
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("other", [-1, 1])
@pytest.mark.parametrize("children", [0, 1])
def test_unclassified_earnings(other, children):
    """A demographic answer cannot establish the earned portion of other income."""
    args = dict(
        year=2026,
        w2_income=15000,
        num_dependents=children,
        num_eitc_children=children,
        schedule_1_income=other,
    )
    unknown = project_2026(**args, eitc_eligible=True)
    barred = project_2026(**args, eitc_eligible=False)
    omitted = project_2026(**args)
    assert unknown.federal_earned_income_credit is None
    assert omitted.federal_earned_income_credit is None
    assert barred.federal_earned_income_credit == 0
    assert "federal.form_1040.line_27a.unclassified_earnings" in {
        a.id for a in unknown.assumptions
    }
    for result in (barred, omitted):
        assert "federal.form_1040.line_27a.unclassified_earnings" not in {
            a.id for a in result.assumptions
        }
        assert result.total_tax == unknown.total_tax
        assert result.federal_child_tax_credit == unknown.federal_child_tax_credit
    known = project_2026(**(args | dict(schedule_1_income=0, eitc_eligible=True)))
    assert known.federal_earned_income_credit > 0
    assert "federal.form_1040.line_27a.unclassified_earnings" not in {
        a.id for a in known.assumptions
    }


@pytest.mark.requires_graph
def test_separate_residence_is_not_eic_eligibility():
    """Even an all-year answer cannot activate the separated-spouse exception."""
    for answer in (None, False, True):
        r = project_2026(
            2026,
            None,
            "Married/Sep",
            1,
            w2_income=12000,
            lived_with_spouse=answer,
            num_eitc_children=1,
            eitc_eligible=True,
        )
        assert r.federal_earned_income_credit is None
        assert "federal.schedule_eic.separate_parent" in {a.id for a in r.assumptions}


@pytest.mark.requires_graph
def test_joint_estimate_and_owner_mirror():
    """An unsplit business uses zero covered wages regardless of household wages."""
    args = dict(year=2026, filing_status="Married/Joint", w2_income=150000)
    household = project_2026(**args, self_employment_income=100000)
    assert {
        state_facts.JOINT_SCHEDULE_SE_ID,
        state_facts.FEDERAL_MEDICARE_WAGES_ID,
    } <= {a.id for a in household.assumptions}
    for owner, other in (("filer", "spouse"), ("spouse", "filer")):
        split = {
            owner + "_self_employment_income": 100000,
            other + "_self_employment_income": 0,
        }
        with pytest.raises(UnsupportedReturnError) as missing:
            project_2026(**args, **split)
        assert missing.value.identifier.endswith("social_security_wages")
        uncovered = project_2026(
            **args,
            **split,
            **{
                owner + "_social_security_wages": 0,
                other + "_social_security_wages": 150000,
            },
        )
        covered = project_2026(
            **args,
            **split,
            **{
                owner + "_social_security_wages": 150000,
                other + "_social_security_wages": 0,
            },
        )
        assert uncovered.total_tax == household.total_tax
        assert uncovered.federal_se_tax > covered.federal_se_tax


@pytest.mark.requires_graph
def test_explicit_false_is_a_business_type_answer():
    """A high income requires an answer even when the public default is false."""
    v = dict(year=2026, w2_income=230000, self_employment_income=10000)
    assert (
        project_2026(**v, qbi_is_sstb=False).federal_qbi_deduction
        > project_2026(**v, qbi_is_sstb=True).federal_qbi_deduction
    )


STATUSES = [
    "Single",
    "Married/Joint",
    "Married/Sep",
    "Head_of_House",
    "Widow(er)",
    "worksheet",
]
# Structural regression counts only. All monetary checks read independent cells.
REACH = {
    "HSA": (16, 11, 0, 0, 0, 0),
    "explicit nonparticipation": (1, 0, 0, 0, 0, 0),
    "Schedule R 13b": (2, 0, 0, 0, 0, 0),
    "alternative reading": (2, 26, 1, 0, 0, 0),
    "box5": (5, 35, 11, 0, 8, 0),
    "care and saver": (0, 8, 0, 0, 0, 0),
    "care expenses": (46, 49, 0, 7, 0, 0),
    "care or saver": (49, 57, 0, 0, 0, 0),
    "component": (0, 0, 0, 0, 0, 133),
    "covered wages": (4, 0, 0, 0, 0, 0),
    "farm": (1, 1, 0, 0, 0, 0),
    "filer_claimable_as_dependent": (2, 9, 0, 0, 1, 0),
    "isolated AMT": (23, 0, 0, 0, 0, 0),
    "line controls": (16, 15, 7, 13, 4, 0),
    "lived_with_spouse": (0, 0, 31, 0, 0, 0),
    "mandatory itemizing": (0, 0, 9, 0, 0, 0),
    "no total": (16, 19, 5, 2, 1, 0),
    "qbi_is_sstb": (6, 2, 0, 0, 0, 0),
    "qualified_overtime": (0, 0, 2, 0, 0, 0),
    "qualified_tips": (0, 0, 2, 0, 0, 0),
    "reached": (1247, 1385, 442, 419, 440, 0),
    "rental_income": (4, 4, 0, 0, 0, 0),
    "repayment": (7, 15, 7, 5, 5, 0),
    "saver": (13, 13, 0, 0, 0, 0),
    "unclassified earnings": (5, 5, 0, 0, 0, 0),
    "spouse_claimable_as_dependent": (0, 13, 0, 0, 0, 0),
    "unknown EIC eligibility": (2, 0, 0, 0, 0, 0),
    "filing_status": (0, 0, 20, 0, 0, 0),
    "filer_self_employment_income": (0, 4, 0, 0, 0, 0),
    "standard_or_itemized": (17, 17, 8, 8, 8, 0),
    "worksheet example": (4, 2, 1, 0, 0, 0),
}


@pytest.mark.requires_graph
def test_public_input_reach():
    """Replay independent totals and determined EIC, pinning each reason by status."""
    compared = Counter()
    actual = Counter((status, reason) for _, _, status, reason, _ in replay(compared))
    assert compared == {
        "total_tax": 3933,
        "federal_total_tax": 3933,
        "federal_taxable_income": 3933,
        "federal_effective_tax_rate": 3933,
        "federal_adjusted_gross_income": 3933,
        "federal_tax_bracket": 3933,
        "federal_income_tax": 3892,
        "federal_amt": 3892,
        "federal_additional_medicare_tax": 3491,
        "federal_child_tax_credit": 3055,
        "federal_qbi_deduction": 2733,
        "federal_se_tax": 2502,
        "federal_niit": 2363,
        "federal_earned_income_credit": 1301,
    }
    assert set(InterpretedTaxReturn.model_fields) == set(compared) | set(
        STATE_DEFAULTS
    ) | {"assumptions"}
    assert actual == Counter(
        {
            (status, reason): n
            for reason, counts in REACH.items()
            for status, n in zip(STATUSES, counts, strict=True)
            if n
        }
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "inputs",
    [
        dict(
            w2_income=80000,
            ira_distributions=5000,
            taxable_ira_distributions=1000,
            num_dependents=1,
            long_term_capital_gains=5000,
            collectibles_gain=1000,
        ),
        dict(
            filing_status="Married/Joint", w2_income=60000, self_employment_income=50000
        ),
        dict(
            filing_status="Married/Joint",
            w2_income=60000,
            filer_self_employment_income=-5000,
            spouse_self_employment_income=0,
            filer_social_security_wages=30000,
            spouse_social_security_wages=30000,
        ),
    ],
)
def test_shared_assumption_identity(year, inputs):
    """Match the released IDs, state, input path and value for shared conventions."""

    def identities(result):
        return {
            (a.id, a.state, a.input_path, a.value)
            for a in result.assumptions
            if a.id.startswith("federal.")
        }

    released = identities(evaluate_return(year=year, backend="graph", **inputs))
    assert released
    projected = identities(project_2026(2026, **inputs))
    assert {row for row in projected if row[0] in {r[0] for r in released}} == released


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("inputs", "missing"),
    [
        ({"num_eitc_children": 0}, "eitc_eligible"),
        ({"eitc_eligible": True}, "num_eitc_children"),
    ],
)
def test_unknown_fields_name_the_missing_fact(inputs, missing):
    """Distinguish an absent EIC fact from a zero rate denominator."""
    result = project_2026(2026, w2_income=1000, **inputs)
    assert (
        result.federal_earned_income_credit is result.federal_effective_tax_rate is None
    )
    records = {
        a.id: a.input_path for a in result.assumptions if a.value == "undetermined"
    }
    assert records == {
        "federal.form_1040.line_27a.missing_eligibility_or_count": missing,
        "federal.form_1040.line_15.effective_rate": None,
    }


@pytest.mark.requires_graph
def test_all_guards_have_public_refusals():
    """Every manifest guard and missing business fact has a public explanation."""
    from tenforty.federal.refusals import REFUSALS, public_errors

    guards = set(_year().coverage["require_zero"])
    assert guards <= REFUSALS.keys()
    for name, rule in REFUSALS.items():
        with pytest.raises(UnsupportedReturnError) as caught, public_errors(7):
            raise DevelopmentRefusalError(
                "internal reason", stage="evaluate", field=name, condition=name
            )
        error = caught.value
        assert type(error) is UnsupportedReturnError
        assert (error.code, error.identifier) == (rule.code, rule.identifier)
        assert error.identifier in str(error)
        assert "internal reason" not in str(error)
        assert error.details["row_index"] == 7
        if name in guards:
            assert name not in str(error)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("inputs", "fact", "reason"),
    [
        (
            dict(filing_status="Married/Sep", w2_income=700000),
            "filing_status",
            "Form 6251",
        ),
        (
            dict(w2_income=700000, state_and_local_taxes=1),
            "standard_or_itemized",
            "section 68",
        ),
        (
            dict(
                filing_status="Married/Joint",
                w2_income=500000,
                filer_self_employment_income=10000,
                spouse_self_employment_income=10000,
                filer_social_security_wages=0,
                spouse_social_security_wages=0,
                qbi_is_sstb=False,
            ),
            "filer_self_employment_income",
            "spouse_self_employment_income",
        ),
        (dict(w2_income=90000, rental_income=-1250000), "rental_income", "Form 461"),
    ],
)
def test_public_refusals(inputs, fact, reason):
    """All public calculation paths name the same input and reason."""
    import tenforty as tf

    for call in (
        tf.evaluate_return,
        tf.evaluate_returns,
        tf.marginal_rate,
        tf.marginal_rates,
    ):
        with pytest.raises(UnsupportedReturnError) as caught:
            call(year=2026, **inputs)
        error = caught.value
        assert type(error) is UnsupportedReturnError
        assert error.identifier == fact
        assert fact in str(error) and reason in str(error)
        assert "require_zero" not in str(error)
        if call is tf.evaluate_returns:
            assert error.details["row_index"] == 0


@pytest.mark.requires_graph
def test_baselines_are_silent():
    """Only facts used by the estimate trigger an assumption record."""
    import tenforty as tf

    wages = dict(w2_income=65000)
    baseline = evaluate_return(2025, **wages).assumptions
    assert baseline == (state_facts.FEDERAL_MEDICARE_WAGES_ASSUMPTION,)
    for extra in (
        {},
        dict(rental_income=0, state_and_local_taxes=0, ordinary_dividends=0),
        dict(eitc_eligible=False),
        dict(eitc_eligible=True, num_eitc_children=0),
    ):
        result = evaluate_return(2026, **wages, **extra)
        assert baseline[0] in result.assumptions
        expected = {
            baseline[0].id,
            "federal.form_1040.line_12f.no_charity",
            "federal.provisional.OrdinaryRoute",
        }
        if extra.get("eitc_eligible"):
            expected.add("federal.provisional.EICLookup")
        assert {a.id for a in result.assumptions} == expected
        assert tf.evaluate_returns(2026, **wages, **extra)["assumptions"][
            0
        ].to_list() == [a.to_json() for a in result.assumptions]
    for args, name in [
        (dict(state_and_local_taxes=25000), "federal.schedule_a.line_5e.no_exclusions"),
        (dict(rental_income=5000), "federal.schedule_e.line_26.passive_rental"),
        (
            dict(social_security_benefits=1000),
            "federal.form_1040.line_6b.current_year_benefits",
        ),
        (dict(qualified_overtime=500), "federal.schedule_1a.line_44.eligible_amounts"),
    ]:
        result = evaluate_return(2026, **wages, **args)
        expected = {baseline[0].id, name, "federal.provisional.OrdinaryRoute"}
        if "state_and_local_taxes" in args:
            expected.add("federal.provisional.ItemizedWorksheet")
        else:
            expected.add("federal.form_1040.line_12f.no_charity")
        if "social_security_benefits" in args:
            expected.add("federal.provisional.SocialSecurityWorksheet")
        assert {a.id for a in result.assumptions} == expected


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("group", "case"),
    [
        ("joint-one-business", "G6-2"),
        ("joint-one-business", "G6-P4lo"),
        ("joint-two-business", "G5-P4lo"),
        ("joint-two-business", "G5-P5hi"),
        ("se-w2-households", "C5"),
    ],
)
def test_minimum_controls_stop_before_total(group, case):
    """The original SE derivations stop at AGI on these five minimum controls."""
    source = Path(__file__).parent / "fixtures" / (group + "-2026") / "cases.csv"
    with source.open() as stream:
        row = next(r for r in csv.DictReader(stream) if r["id"] == case)
    args, missing = _request(group, row)
    assert not missing and _cell(row, "24a") is None
    result = project_2026(**args)
    assert result.federal_adjusted_gross_income == _cell(row, "11a")
    assert "federal.form_8995.line_16.material_participation" in {
        a.id for a in result.assumptions
    }


@pytest.mark.parametrize(
    "status", ["Single", "Married/Joint", "Married/Sep", "Head_of_House", "Widow(er)"]
)
def test_loss_carryforward_disclosure(status):
    """Report a net loss independently of filing status and owner split."""
    for profit in (-1000, 1000):
        r = project_2026(
            2026, filing_status=status, w2_income=80000, self_employment_income=profit
        )
        assert (
            "federal.form_8995.qbi_loss_carryforward_not_tracked"
            in {a.id for a in r.assumptions}
        ) == (profit < 0)


@pytest.mark.parametrize(
    "age,blind", [(True, False), (False, True), (True, True), (False, False)]
)
def test_spouse_standard_deduction_conditions(age, blind):
    """Only the standard deduction uses the extra spouse boxes."""
    for election in ("Standard", "Itemized"):
        r = project_2026(
            2026,
            filing_status="Married/Sep",
            w2_income=80000,
            spouse_65_or_older=age,
            spouse_blind=blind,
            standard_or_itemized=election,
        )
        assert (
            "federal.form_1040.line_12e.spouse_eligibility"
            in {a.id for a in r.assumptions}
        ) == ((age or blind) and election == "Standard")

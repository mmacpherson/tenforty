"""Exercise the scalar contract without crossing the public year gate."""

from collections import Counter
from inspect import signature

import pytest
from pydantic import ValidationError

from scripts.generate_federal_preview import MARKER as MANIFEST_MARKER
from scripts.generate_federal_preview import PAGE
from tenforty import evaluate_return
from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.development_projection import project_2026
from tests.fixtures.projection_policy import MARKER, RULES, Estimate, render
from tests.fixtures.projection_replay import replay


def test_public_signature_and_omission_table():
    """Each argument belongs to one decision, including nullable and keyword-only ones."""
    public = signature(evaluate_return)
    assert signature(project_2026) == public
    assert Counter(
        k for rule in RULES.values() for k in rule.parameters.split()
    ) == Counter(public.parameters.keys())
    assert {k for k, r in RULES.items() if r.open_decision} == {
        "charity",
        "components",
        "participation",
        "elections",
        "claim",
    }
    text = PAGE.read_text(encoding="utf-8")
    assert text.count(MARKER) == 1
    assert text[text.index(MARKER) : text.index(MANIFEST_MARKER)] == render(public), (
        "Run python -m tests.fixtures.projection_policy"
    )


def test_no_attestations_or_private_parameters():
    """Extra household facts stay outside the scalar contract."""
    with pytest.raises(DevelopmentRefusalError) as missing:
        Estimate().account(["NewUnverifiedFact"])
    assert missing.value.field == "NewUnverifiedFact"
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
        evaluate_return(2026, backend="graph")


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("inputs", "field"),
    [
        ({}, "year"),
        ({"year": 2026, "backend": "ots"}, "backend"),
        ({"year": 2026, "state": "CA", "allow_unvalidated": True}, "state"),
        ({"year": 2026, "w2_income": True}, "w2_income"),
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
            {"year": 2026, "num_dependents": 1, "schedule_1_income": 1},
            "schedule_1_income",
        ),
        (
            {"year": 2026, "w2_income": 60_000, "self_employment_income": 1500},
            "MaterialParticipation",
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
    with pytest.raises(DevelopmentRefusalError) as exc:
        project_2026(**inputs)
    assert exc.value.field == field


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
    assert "preview.children" in {a.id for a in omitted.assumptions}
    assert "preview.children" not in {a.id for a in other.assumptions}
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
        assert unlinked.federal_earned_income_credit is None
        assert unlinked.total_tax == omitted.total_tax
        assert "preview.counts" in {a.id for a in unlinked.assumptions}
        assert (
            evaluate_return(
                **(args | fields | dict(year=2025, backend="graph"))
            ).federal_earned_income_credit
            is not None
        )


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
        assert r.federal_earned_income_credit == 0
        assert "preview.eic" in {a.id for a in r.assumptions}


@pytest.mark.requires_graph
def test_joint_estimate_and_owner_mirror():
    """An unsplit business uses zero covered wages regardless of household wages."""
    args = dict(year=2026, filing_status="Married/Joint", w2_income=150000)
    household = project_2026(**args, self_employment_income=100000)
    assert {"preview.owners", "preview.medicare"} <= {
        a.id for a in household.assumptions
    }
    for owner, other in (("filer", "spouse"), ("spouse", "filer")):
        split = {
            owner + "_self_employment_income": 100000,
            other + "_self_employment_income": 0,
        }
        with pytest.raises(DevelopmentRefusalError) as missing:
            project_2026(**args, **split)
        assert missing.value.field.endswith("social_security_wages")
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
    "MaterialParticipation": (67, 88, 23, 18, 18, 0),
    "Schedule R 13b": (2, 0, 0, 0, 0, 0),
    "alternative reading": (2, 2, 1, 0, 0, 0),
    "box5": (5, 35, 11, 0, 8, 0),
    "care and saver": (0, 8, 0, 0, 0, 0),
    "care expenses": (46, 49, 0, 7, 0, 0),
    "care or saver": (49, 57, 0, 0, 0, 0),
    "component": (0, 0, 0, 0, 0, 133),
    "covered wages": (4, 0, 0, 0, 0, 0),
    "farm": (1, 1, 0, 0, 0, 0),
    "filer_claimable_as_dependent": (2, 9, 0, 0, 1, 0),
    "filer_self_employment_income": (0, 2, 0, 0, 0, 0),
    "filer_social_security_wages": (0, 4, 0, 0, 0, 0),
    "incentive_stock_option_gains": (2, 0, 9, 0, 0, 0),
    "income": (0, 0, 3, 0, 0, 0),
    "isolated AMT": (23, 0, 0, 0, 0, 0),
    "line controls": (16, 15, 7, 13, 4, 0),
    "lived_with_spouse": (0, 0, 31, 0, 0, 0),
    "long_term_capital_gains": (1, 1, 0, 0, 0, 0),
    "mandatory itemizing": (0, 0, 9, 0, 0, 0),
    "no total": (15, 15, 5, 2, 1, 0),
    "ordinary_dividends": (1, 1, 0, 0, 0, 0),
    "qbi_is_sstb": (6, 2, 0, 0, 0, 0),
    "qualified_overtime": (0, 0, 2, 0, 0, 0),
    "qualified_tips": (0, 0, 2, 0, 0, 0),
    "reached": (1123, 1197, 385, 385, 405, 0),
    "rental_income": (5, 5, 0, 0, 0, 0),
    "repayment": (7, 15, 7, 5, 5, 0),
    "saver": (13, 13, 0, 0, 0, 0),
    "schedule_1_income": (5, 5, 0, 0, 0, 0),
    "self_employment_income": (2, 0, 0, 0, 0, 0),
    "separated exception": (0, 0, 21, 0, 0, 0),
    "spouse_claimable_as_dependent": (0, 13, 0, 0, 0, 0),
    "tax_exempt_interest": (1, 1, 0, 0, 0, 0),
    "taxable_interest": (1, 1, 0, 0, 0, 0),
    "us_form_8995_Over": (0, 4, 0, 0, 0, 0),
    "us_schedule_a_Over": (31, 34, 16, 22, 25, 0),
    "w2_income": (1, 1, 13, 0, 0, 0),
    "worksheet example": (4, 2, 1, 0, 0, 0),
}


@pytest.mark.requires_graph
def test_public_input_reach():
    """Replay independent totals and determined EIC, pinning each reason by status."""
    actual = Counter((status, reason) for _, _, status, reason, _ in replay())
    assert actual == Counter(
        {
            (status, reason): n
            for reason, counts in REACH.items()
            for status, n in zip(STATUSES, counts, strict=True)
            if n
        }
    )

"""2025 scalar surface against independently derived 2026 household fixtures."""

import csv
from dataclasses import replace
from decimal import Decimal, Inexact, Rounded, localcontext
from inspect import signature
from pathlib import Path

import pytest

from tenforty import evaluate_return
from tenforty.models import FederalItemized
from tenforty.state_facts import OH
from tests.development_runner import DevelopmentRefusalError, load_development_year
from tests.fixtures.development_preparation import (
    HANDLED,
    NEUTRAL,
    HouseholdFacts,
    evaluate_2026,
)


def test_every_scalar_parameter_has_a_policy():
    """Adding a parameter requires a new preparation or refusal witness."""
    parameters = signature(evaluate_return).parameters
    assert parameters["year"].default == 2025
    assert HANDLED == {
        "year",
        "filing_status",
        "backend",
        "standard_or_itemized",
        "w2_income",
        "num_dependents",
        "num_ctc_dependents",
        "taxable_interest",
        "ordinary_dividends",
    }
    assert HANDLED.isdisjoint(NEUTRAL)
    assert parameters.keys() == HANDLED | NEUTRAL.keys()
    assert {name: parameters[name].default for name in NEUTRAL} == NEUTRAL


@pytest.fixture(scope="module")
def loaded():
    """Authenticate the private artifacts once for these scalar calls."""
    return load_development_year(2026)


def _facts(loaded, status="Single", variant=None, box5=50000, **extra):
    household = next(
        h for h in loaded.coverage["households"] if h["filing_status"] == status
    )
    policy = household[variant] if variant else household
    return HouseholdFacts(
        confirmations=dict.fromkeys(policy["confirm_true"], True),
        exclusions=dict.fromkeys(
            policy.get("exclude_true", household["exclude_true"]), True
        ),
        spouse_confirmations=dict.fromkeys(household["spouse_confirm_true"], True),
        primary_box5=box5,
        **extra,
    )


def _witness(name):
    if name == "state":
        return "OH"
    if name == "state_facts":
        return OH(taxable_other_income=1)
    if name == "federal_itemized":
        return FederalItemized(regular_tax=1, amt=1)
    if name == "on_error":
        return "ignore"
    if name in ("lived_with_spouse", "eitc_eligible"):
        return False
    if NEUTRAL[name] is False:
        return True
    return 1


@pytest.mark.requires_graph
@pytest.mark.parametrize("name", NEUTRAL)
def test_unavailable_input_refused_by_name(loaded, name):
    """Exercise each unsupported argument with a non-default value."""
    with pytest.raises(DevelopmentRefusalError) as exc:
        evaluate_2026(
            loaded, _facts(loaded), 2026, w2_income=50000, **{name: _witness(name)}
        )
    assert (exc.value.stage, exc.value.field) == ("prepare", name)
    assert name in str(exc.value)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("name", "value"),
    [
        ("year", 2025),
        ("backend", "ots"),
        ("standard_or_itemized", "Itemized"),
        ("filing_status", "Unknown"),
        ("num_dependents", -1),
        ("num_ctc_dependents", 1),
        ("taxable_interest", -1),
        ("ordinary_dividends", 0.001),
        ("w2_income", True),
        ("spouse_blind", 0),
        ("filer_self_employment_income", 0),
        ("spouse_self_employment_income", 0),
        ("filer_social_security_wages", 0),
        ("spouse_social_security_wages", 0),
        ("taxable_ira_distributions", 0),
        ("taxable_pensions", 0),
        ("num_eitc_children", 0),
        ("rental_income", False),
    ],
)
def test_named_scope_errors(loaded, name, value):
    """Reject values outside the supported domain at their argument."""
    with pytest.raises(DevelopmentRefusalError) as exc:
        evaluate_2026(
            loaded, _facts(loaded), **{"year": 2026, "w2_income": 50000, name: value}
        )
    assert exc.value.field == name


def _rows(slice_name):
    with (Path(__file__).parent / "fixtures" / f"{slice_name}-2026" / "cases.csv").open(
        encoding="utf-8"
    ) as handle:
        return list(csv.DictReader(handle))


# The fixture admission notes and cases.csv inputs determine the failing
# boundary. Pin the first check even where several exclusions apply. The
# scalar adapter rejects MFS interest and qualified dividends before admission.
_REFUSALS = {
    # wages-2026/admission.md and joint-wages-2026/evidence.md
    **{f"W{i:02}": ("admit", "box1") for i in range(1, 8)},
    "J01": ("admit", "box1"),
    "J21": ("admit", "box1"),
    "J27": ("admit", "box5"),
    # mfs-wages-2026: C1 is above the wage ceiling even below the AMT edge.
    "G1-125000-hi": ("admit", "box1"),
    "G1-0.99": ("admit", "box1"),
    "G2-b5-125000.01": ("admit", "box5"),
    **{f"C1-6251-{edge}": ("admit", "box1") for edge in ("lo", "at", "hi")},
    **{
        f"C2-8960-{edge}": ("prepare", "taxable_interest")
        for edge in ("lo", "at", "hi")
    },
    # interest-dividends-2026/cases.csv, reason column
    "S3-hi": ("evaluate", "wages_OverNIIT"),
    "J3-hi": ("evaluate", "wages_OverNIIT"),
    "S4-wage": ("admit", "box1"),
    "J4-wage": ("admit", "box1"),
    "S4-qdiv": ("prepare", "qualified_dividends"),
    # dependent-households-2026: A0 below the floor, D2 above the ceiling.
    **{
        f"{status}-{edge}": ("admit", "box1")
        for status in "SHJ"
        for edge in ("A0", "D2")
    },
    # qss-wages-2026: wage admission precedes the EIC and phase-out guards.
    "G1-62974-lo": ("admit", "box1"),
    "G1-200000-hi": ("admit", "box1"),
    "G3-b5-200000.01": ("admit", "box5"),
}


def _check(loaded, facts, status, wages, row, admitted, **inputs):
    def run():
        return evaluate_2026(
            loaded, facts, 2026, None, status, w2_income=wages, **inputs
        )

    assert admitted == (row["id"] not in _REFUSALS), row["id"]
    if admitted:
        expected = row.get("F1040_L24a", row.get("L24a"))
        assert run() == {"L24a": pytest.approx(float(expected), abs=1e-8, rel=0)}, row[
            "id"
        ]
    else:
        with pytest.raises(DevelopmentRefusalError) as exc:
            run()
        assert (exc.value.stage, exc.value.field) == _REFUSALS[row["id"]], row["id"]


@pytest.mark.requires_graph
def test_scalar_call_conventions(loaded):
    """Replay W12 positionally and by keyword, including explicit defaults."""
    row = next(r for r in _rows("wages") if r["id"] == "W12")
    facts = _facts(loaded)
    assert (
        evaluate_2026(
            loaded,
            facts,
            2026,
            None,
            "Single",
            0,
            0,
            "Standard",
            50000,
            backend="graph",
        )
        == evaluate_2026(loaded, facts, year=2026, w2_income=50000, **NEUTRAL)
        == {"L24a": float(row["L24a"])}
    )
    with pytest.raises(TypeError, match="wages"):
        evaluate_2026(loaded, facts, 2026, wages=50000)
    with pytest.raises(DevelopmentRefusalError, match="year"):
        evaluate_2026(loaded, facts, w2_income=50000)
    with pytest.raises(DevelopmentRefusalError, match="ResidentAllYear"):
        evaluate_2026(loaded, replace(facts, confirmations={}), 2026, w2_income=50000)


@pytest.mark.requires_graph
def test_single_wages(loaded):
    """The childless floor applies before ordinary tax reaches the public-shaped call."""
    for row in _rows("wages"):
        wages = Decimal(row["wages"])
        _check(loaded, _facts(loaded, box5=wages), "Single", wages, row, wages >= 19540)


@pytest.mark.requires_graph
def test_joint_and_separate_wages(loaded):
    """Exercise both wage splits and independent Medicare wage bounds."""
    for row in _rows("joint-wages"):
        status = "Married/Joint"
        spouse = Decimal(row["box1b"])
        facts = _facts(
            loaded,
            status,
            box5=Decimal(row["box5a"]),
            spouse_box1=spouse,
            spouse_box5=Decimal(row["box5b"]),
        )
        wages = Decimal(row["box1a"]) + spouse
        with localcontext() as context:
            context.prec = 4
            context.traps[Inexact] = context.traps[Rounded] = True
            _check(
                loaded,
                facts,
                status,
                wages,
                row,
                row["id"] not in {"J01", "J21", "J27"},
            )
    for row in _rows("mfs-wages"):
        status = "Married/Sep"
        facts = _facts(loaded, status, box5=Decimal(row["box5"]))
        _check(
            loaded,
            facts,
            status,
            Decimal(row["box1"]),
            row,
            row["admit"] == "yes",
            taxable_interest=Decimal(row["taxable_interest"] or 0),
        )


@pytest.mark.requires_graph
def test_interest_and_dividends(loaded):
    """Replay Schedule B and the investment and earned-income guards."""
    for row in _rows("interest-dividends"):
        status = {"single": "Single", "joint": "Married/Joint"}[row["status"]]
        primary = Decimal(row["wages_primary"])
        spouse = Decimal(row["wages_spouse"]) if row["wages_spouse"] else None
        interest, ordinary = (
            Decimal(row["interest"]),
            Decimal(row["ordinary_dividends"]),
        )
        variant = "interest_dividends" if interest or ordinary else None
        facts = _facts(
            loaded, status, variant, primary, spouse_box1=spouse, spouse_box5=spouse
        )
        _check(
            loaded,
            facts,
            status,
            primary + (spouse or 0),
            row,
            row["admit"] == "yes",
            taxable_interest=interest,
            ordinary_dividends=ordinary,
            qualified_dividends=Decimal(row["qualified_dividends"]),
        )


@pytest.mark.requires_graph
def test_child_and_other_dependent_counts(loaded):
    """Replay Schedule 8812 Part I with explicit qualifying child counts."""
    for row in _rows("dependent-households") + _rows("qss-wages"):
        if "status" in row:
            status = {
                "single": "Single",
                "mfj": "Married/Joint",
                "hoh": "Head_of_House",
            }[row["status"]]
            wages, box5 = Decimal(row["wages_total"]), Decimal(row["W2_box5_primary"])
            spouse = (
                {f"spouse_box{n}": Decimal(row[f"W2_box{n}_spouse"]) for n in (1, 5)}
                if status == "Married/Joint"
                else {}
            )
        else:
            status = "Widow(er)"
            wages, box5 = Decimal(row["box1"]), Decimal(row["box5"])
            spouse = {}
        facts = _facts(
            loaded,
            status,
            "dependents",
            box5,
            supplied_limit=Decimal(row["S8812_L13"] or 0),
            **spouse,
        )
        children = int(row["n_qualifying_children"])
        _check(
            loaded,
            facts,
            status,
            wages,
            row,
            row["admit"] in ("ADMIT", "yes"),
            num_dependents=children + int(row["n_other_dependents"]),
            num_ctc_dependents=children,
        )


@pytest.mark.requires_graph
def test_partial_households_refuse_before_evaluation(loaded):
    """Check omission and incompatible variants before running the graph."""
    facts = _facts(loaded, variant="dependents")
    for field, kwargs in [
        ("num_ctc_dependents", {}),
        ("supplied_limit", {"num_ctc_dependents": 1}),
        ("ordinary_dividends", {"num_ctc_dependents": 1, "ordinary_dividends": 1}),
    ]:
        with pytest.raises(DevelopmentRefusalError) as exc:
            evaluate_2026(
                loaded, facts, 2026, w2_income=75000, num_dependents=1, **kwargs
            )
        assert exc.value.field == field


@pytest.mark.requires_graph
def test_provisional_limit_reaches_graph_guard(loaded):
    """Mutating S-B1 by a cent must fail the line 13 identity."""
    row = next(r for r in _rows("dependent-households") if r["id"] == "S-B1")
    wages = Decimal(row["wages_total"])
    facts = _facts(
        loaded,
        variant="dependents",
        box5=wages,
        supplied_limit=Decimal(row["S8812_L13"]) + Decimal("0.01"),
    )
    with pytest.raises(DevelopmentRefusalError) as exc:
        evaluate_2026(
            loaded, facts, 2026, w2_income=wages, num_dependents=1, num_ctc_dependents=1
        )
    assert exc.value.stage == "evaluate"
    assert "Mismatch" in exc.value.field


@pytest.mark.requires_graph
def test_joint_owner_facts_cannot_be_inferred(loaded):
    """Each spouse supplies their own eligibility and wage facts."""
    status = "Married/Joint"
    facts = _facts(loaded, status, spouse_box1=25000, spouse_box5=25000)
    for mutation, name in [
        ({"spouse_confirmations": {}}, "spouse_confirmations"),
        ({"spouse_box1": None}, "spouse_box1"),
        ({"spouse_box5": None}, "w2_boxes.spouse.5"),
        ({"spouse_box1": 75001}, "w2_income"),
    ]:
        with pytest.raises(DevelopmentRefusalError) as exc:
            evaluate_2026(
                loaded, replace(facts, **mutation), 2026, None, status, w2_income=75000
            )
        assert exc.value.field.startswith(name)

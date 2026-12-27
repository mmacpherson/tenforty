"""2025 scalar surface against independently derived 2026 household fixtures."""

import csv
from dataclasses import replace
from decimal import Decimal, Inexact, Rounded, localcontext
from inspect import signature
from pathlib import Path

import pytest

from tenforty import core, evaluate_return, evaluate_returns
from tenforty.models import FederalItemized, LegacyItemizedDeductionsWarning
from tenforty.state_facts import OH
from tests.development_runner import DevelopmentRefusalError, load_development_year
from tests.fixtures.combined_replay import check_combined_replay
from tests.fixtures.development_preparation import (
    HANDLED,
    NEUTRAL,
    BatchRefusal,
    HouseholdFacts,
    evaluate_2026,
    evaluate_returns_2026,
    result_2026,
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
def test_unavailable_input_refused_by_name(loaded, name, recwarn):
    """Exercise each unsupported argument with a non-default value."""
    with pytest.raises(DevelopmentRefusalError) as exc:
        evaluate_2026(
            loaded, _facts(loaded), 2026, w2_income=50000, **{name: _witness(name)}
        )
    assert (exc.value.stage, exc.value.field) == ("prepare", name)
    assert name in str(exc.value)
    if name == "itemized_deductions":
        recwarn.pop(LegacyItemizedDeductionsWarning)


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
    args = (loaded, facts, 2026, None, status)
    check_combined_replay(
        loaded, facts, year=2026, filing_status=status, w2_income=wages, **inputs
    )
    assert admitted == (row["id"] not in _REFUSALS), row["id"]
    if not admitted:
        for call in (evaluate_2026, evaluate_returns_2026):
            with pytest.raises(DevelopmentRefusalError) as exc:
                call(*args, w2_income=wages, **inputs)
            assert (exc.value.stage, exc.value.field) == _REFUSALS[row["id"]], row["id"]
        return

    scalar = result_2026(*args, w2_income=wages, **inputs)
    assert evaluate_2026(*args, w2_income=wages, **inputs) == {
        "L24a": scalar.federal_total_tax
    }
    frame = evaluate_returns_2026(*args, w2_income=wages, **inputs)
    assert frame.schema == core.BATCH_SCHEMA
    batch = frame.row(0, named=True)
    for name, value in scalar.model_dump(exclude={"assumptions"}).items():
        assert batch[name] == value, (row["id"], name)
    assert scalar.assumptions == ()
    assert batch["assumptions"] == []
    assert scalar.federal_earned_income_credit is None
    assert scalar.total_tax == scalar.federal_total_tax == scalar.federal_income_tax
    assert scalar.federal_amt == scalar.federal_se_tax == scalar.federal_niit == 0
    assert scalar.federal_qbi_deduction == scalar.federal_additional_medicare_tax == 0
    assert (
        scalar.state_total_tax
        == scalar.state_taxable_income
        == scalar.state_adjusted_gross_income
        == 0
    )
    assert scalar.state_effective_tax_rate is scalar.state_tax_bracket is None
    for line, actual in (
        ("L11a", scalar.federal_adjusted_gross_income),
        ("L15", scalar.federal_taxable_income),
        ("L19", scalar.federal_child_tax_credit),
        ("L24a", scalar.federal_total_tax),
    ):
        expected = row.get("F1040_" + line, row.get(line))
        if line == "L19" and expected is None:
            assert actual == 0
        else:
            assert actual == pytest.approx(float(expected), abs=1e-8, rel=0), (
                row["id"],
                line,
            )
    if scalar.federal_taxable_income > 0:
        assert (
            scalar.federal_effective_tax_rate
            == scalar.federal_total_tax / scalar.federal_taxable_income * 100
        )
    else:
        assert scalar.federal_effective_tax_rate is None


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


def test_batch_signature_tracks_scalar():
    """The only additional argument is the cross/zip mode."""
    scalar = signature(evaluate_return).parameters
    batch = signature(evaluate_returns).parameters
    assert batch.keys() == scalar.keys() | {"mode"}
    assert batch["mode"].default == "cross"
    assert [name for name in batch if name != "mode"] == list(scalar)
    for name, param in scalar.items():
        assert batch[name].default == param.default
        assert batch[name].kind == param.kind


@pytest.mark.requires_graph
def test_joint_bracket_at_threshold(loaded):
    """Independent derivation, joint-wages-2026/evidence.md J10-J12.

    https://www.irs.gov/pub/irs-pdf/p1040.pdf#page=14 Section B.
    Use the rate in the listed worksheet row, including its upper end.
    """
    rows = [r for r in _rows("joint-wages") if r["id"] in {"J10", "J11", "J12"}]
    facts = [
        _facts(
            loaded,
            "Married/Joint",
            box5=Decimal(r["box5a"]),
            spouse_box1=Decimal(r["box1b"]),
            spouse_box5=Decimal(r["box5b"]),
        )
        for r in rows
    ]
    frame = evaluate_returns_2026(
        loaded,
        facts,
        2026,
        filing_status=["Married/Joint"],
        w2_income=[Decimal(r["box1a"]) + Decimal(r["box1b"]) for r in rows],
        mode="zip",
    )
    assert frame["federal_tax_bracket"].to_list() == [12, 12, 22]


@pytest.mark.requires_graph
@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_batch_order_and_echo(loaded, mode):
    """Exercise scalar and singleton broadcasting, duplicate rows and input order."""
    statuses = ["Single", "Married/Sep", "Single"]
    wages = [50000, 60000, 50000]
    pairs = (
        [(s, w) for s in statuses for w in wages]
        if mode == "cross"
        else list(zip(statuses, wages, strict=True))
    )
    facts = [_facts(loaded, s, box5=w) for s, w in pairs]
    frame = evaluate_returns_2026(
        loaded,
        facts,
        [2026],
        None,
        statuses,
        w2_income=wages,
        num_ctc_dependents=[0],
        backend="graph",
        mode=mode,
    )
    assert frame.schema == core.BATCH_SCHEMA
    assert frame.height == len(pairs)
    for i, (s, w) in enumerate(pairs):
        row = frame.row(i, named=True)
        assert (row["year"], row["filing_status"], row["w2_income"]) == (2026, s, w)
        assert row["num_ctc_dependents"] == 0
        assert row["filer_social_security_wages"] is None
        assert row["federal_itemized_amt"] is row["state_facts"] is None
        scalar = result_2026(
            loaded,
            facts[i],
            2026,
            None,
            s,
            w2_income=w,
            num_ctc_dependents=0,
            backend="graph",
        )
        for key, value in scalar.model_dump(exclude={"assumptions"}).items():
            assert row[key] == value


@pytest.mark.requires_graph
@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_batch_errors_keep_original_position(loaded, mode, monkeypatch):
    """A later admission failure must preempt evaluation of the first row."""
    from tests.fixtures import development_preparation

    def unexpected(*args):
        pytest.fail("The batch started evaluating before every row was admitted")

    monkeypatch.setattr(development_preparation, "_result", unexpected)
    for change, stage, field in [
        ({"w2_income": [50000, 1]}, "admit", "box1"),
        (
            {"spouse_self_employment_income": [None, 0]},
            "prepare",
            "spouse_self_employment_income",
        ),
        ({"year": [2026, 2025]}, "prepare", "year"),
        ({"state": [None, "MA"]}, "prepare", "state"),
    ]:
        with pytest.raises(BatchRefusal, match="Row 1:") as exc:
            evaluate_returns_2026(
                loaded,
                _facts(loaded),
                mode=mode,
                **{"year": 2026, "w2_income": 50000, **change},
            )
        assert (exc.value.row_index, exc.value.stage, exc.value.field) == (
            1,
            stage,
            field,
        )


@pytest.mark.requires_graph
def test_cross_graph_refusal_position(loaded):
    """Only the last combination exceeds the S3 investment guard."""
    facts = _facts(loaded, variant="interest_dividends", box5=198000)
    with pytest.raises(BatchRefusal) as exc:
        evaluate_returns_2026(
            loaded,
            facts,
            2026,
            w2_income=[197999, 198000],
            taxable_interest=1000,
            ordinary_dividends=[1000, 1000.01],
        )
    assert (exc.value.row_index, exc.value.stage, exc.value.field) == (
        3,
        "evaluate",
        "wages_OverNIIT",
    )


@pytest.mark.requires_graph
def test_batch_shape_and_controls(loaded):
    """An empty product still has a schema and validates call-wide options."""
    for mode in ("cross", "zip"):
        frame = evaluate_returns_2026(loaded, [], 2026, w2_income=[], mode=mode)
        assert frame.height == 0 and frame.schema == core.BATCH_SCHEMA
    for key, value in [
        ("mode", "unknown"),
        ("state", "MA"),
        ("spouse_self_employment_income", [0]),
        ("backend", "ots"),
        ("allow_unvalidated", True),
        ("state_facts", OH(taxable_other_income=5)),
        ("on_error", "ignore"),
    ]:
        with pytest.raises(DevelopmentRefusalError) as exc:
            evaluate_returns_2026(loaded, [], 2026, w2_income=[], **{key: value})
        assert exc.value.field == key
    with pytest.raises(ValueError, match="filing_status=2, w2_income=3"):
        evaluate_returns_2026(
            loaded,
            _facts(loaded),
            2026,
            filing_status=["Single", "Married/Sep"],
            w2_income=[50000] * 3,
            mode="zip",
        )
    with pytest.raises(DevelopmentRefusalError, match="facts"):
        evaluate_returns_2026(loaded, [_facts(loaded)], 2026, w2_income=[50000] * 2)


@pytest.mark.requires_graph
def test_batch_preserves_assumption_metadata(loaded, monkeypatch):
    """Exercise the frame transport with a synthetic record and a failed result."""
    from tenforty.models import Assumption, InterpretedTaxReturn
    from tests.fixtures import development_preparation

    record = Assumption(
        id="test.transport",
        state=None,
        input_path="w2_income",
        value=0,
        text="Test record",
    )
    results = iter(
        [InterpretedTaxReturn(assumptions=(record,)), InterpretedTaxReturn.failed()]
    )
    monkeypatch.setattr(development_preparation, "_result", lambda *_: next(results))
    frame = evaluate_returns_2026(
        loaded, _facts(loaded), 2026, w2_income=[50000, 50000]
    )
    assert frame["assumptions"].to_list() == [[record.to_json()], None]

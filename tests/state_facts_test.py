"""state_facts: explicit state-specific facts, required facts and reported assumptions.

The acceptance matrix is Astra's AST-24 verdict on revision 3 of the design
(required facts, the batch projection rule, record and schema commitments).
"""

import json
import math
from typing import ClassVar

import polars as pl
import pytest
from pydantic import ValidationError

import tenforty
from tenforty import FederalItemized, core, state_facts
from tenforty._ots_catalog import use_ots_catalog
from tenforty.backends import graph as graph_backend
from tenforty.backends.graph import GraphBackend
from tenforty.models import (
    METADATA_OUTPUT_FIELDS,
    NUMERIC_OUTPUT_FIELDS,
    InterpretedTaxReturn,
    UnsupportedInputError,
    UnsupportedReturnError,
)
from tenforty.state_facts import OH, Assumption
from tests.fixtures.ots_reference import (
    REFERENCE_OTS,
    evaluate_return,
    evaluate_returns,
)

OH_FIELD = "spouses_both_have_qualifying_income"
MA_ONE_EARNER = "ma.form_1.line_11.one_earner"

requires_graph = pytest.mark.requires_graph


@pytest.fixture
def engine_calls(monkeypatch):
    """Count every engine evaluation, scalar and batch."""
    calls: list[str] = []
    real_ots = core.evaluate_natural_input_form
    real_evaluate = GraphBackend.evaluate
    real_batch = GraphBackend.evaluate_batch

    def ots(*args, **kwargs):
        calls.append("ots")
        return real_ots(*args, **kwargs)

    def graph_evaluate(self, *args, **kwargs):
        calls.append("graph")
        return real_evaluate(self, *args, **kwargs)

    def graph_batch(self, *args, **kwargs):
        calls.append("graph-batch")
        return real_batch(self, *args, **kwargs)

    monkeypatch.setattr(core, "evaluate_natural_input_form", ots)
    monkeypatch.setattr(GraphBackend, "evaluate", graph_evaluate)
    monkeypatch.setattr(GraphBackend, "evaluate_batch", graph_batch)
    return calls


FAKE_FIELD = "example_fact"


class FakeTX(state_facts.StateFacts):
    """A fact model for a graph form without declarations."""

    state: ClassVar[str] = "TX"

    example_fact: bool | None = None


@pytest.fixture
def fake_lowering(monkeypatch):
    """Register a graph fact that reaches the graph through FACT_LOWERINGS.

    A declared form sets its facts' nodes itself; only an undeclared form needs a
    lowering, and no shipped fact uses one now that OH is declared. This fake is
    required on TX Married/Joint returns; its lowering records what reaches it
    and sets no node.
    """
    received: list[tuple[str, bool]] = []

    def lower(tax_input, value):
        received.append((tax_input.filing_status.value, value))
        return {}

    descriptor = state_facts.FactDescriptor(
        state="TX",
        name=FAKE_FIELD,
        value_type="boolean",
        constraints=(),
        statuses=("Married/Joint",),
        years=(2024, 2025),
        convention=None,
        honoured_by=("graph",),
        required_by=("graph",),
        description="An example fact.",
        source="tests/state_facts_test.py",
    )
    monkeypatch.setitem(state_facts.MODELS, "TX", FakeTX)
    monkeypatch.setattr(
        state_facts, "_DESCRIPTORS", (*state_facts._DESCRIPTORS, descriptor)
    )
    monkeypatch.setitem(graph_backend.FACT_LOWERINGS, ("TX", FAKE_FIELD), lower)
    return received


def _tx(status="Married/Joint", **kwargs):
    return {
        "year": 2024,
        "state": "TX",
        "filing_status": status,
        "w2_income": 90_000,
        "backend": "graph",
        **kwargs,
    }


def _oh(status="Married/Joint", **kwargs):
    return {
        "year": 2024,
        "state": "OH",
        "filing_status": status,
        "w2_income": 90_000,
        "backend": "graph",
        **kwargs,
        "allow_unvalidated": True,
    }


# --- Models -------------------------------------------------------------------


def test_models_are_frozen_strict_and_closed():
    """No coercion of booleans, no extra fields, no mutation."""
    with pytest.raises(ValidationError):
        OH(spouses_both_have_qualifying_income=1)
    with pytest.raises(ValidationError):
        OH(spouses_both_have_qualifying_income="true")
    with pytest.raises(ValidationError):
        OH(joint_credit=True)
    facts = OH(spouses_both_have_qualifying_income=False)
    with pytest.raises(ValidationError):
        facts.spouses_both_have_qualifying_income = True


def test_explicit_false_is_supplied_and_none_is_not():
    """False never collapses to missing; an all-None model echoes as null."""
    assert OH(spouses_both_have_qualifying_income=False).to_json() == (
        '{"spouses_both_have_qualifying_income":false,"state":"OH"}'
    )
    assert OH().to_json() is None


def test_only_registered_models_are_accepted():
    """A subclass is not a documented model and is refused."""

    class Imitation(OH):
        pass

    with pytest.raises(ValueError, match="registered"):
        evaluate_return(**_oh(), state_facts=Imitation())


def test_a_tuple_needs_distinct_states():
    """Two models for one state are refused."""
    with pytest.raises(ValueError, match="distinct"):
        evaluate_returns(**_oh(), state_facts=(OH(), OH()))


# --- Acceptance matrix (AST-24) -------------------------------------------------


@requires_graph
def test_graph_oh_single_without_facts_is_accepted():
    """No OH requirement for Single."""
    assert evaluate_return(**_oh("Single")).state_total_tax >= 0


@requires_graph
def test_graph_oh_single_with_mfj_only_fact_is_refused(engine_calls):
    """The fact has no applicable row: wholly inapplicable."""
    with pytest.raises(UnsupportedInputError, match=OH_FIELD):
        evaluate_return(
            **_oh("Single"), state_facts=OH(spouses_both_have_qualifying_income=True)
        )
    assert engine_calls == []


@requires_graph
@pytest.mark.parametrize("facts", [None, OH(), ()], ids=["absent", "all-none", "empty"])
def test_graph_oh_mfj_without_the_fact_is_refused(engine_calls, facts):
    """Missing required fact: the error names it and shows how to pass it."""
    with pytest.raises(UnsupportedInputError) as refusal:
        evaluate_return(**_oh(), state_facts=facts)
    message = str(refusal.value)
    assert OH_FIELD in message
    assert "state_facts=tenforty.state_facts.OH(" in message
    assert engine_calls == []


@requires_graph
@pytest.mark.parametrize("value", [True, False])
def test_graph_mfj_with_the_fact_is_accepted(fake_lowering, value):
    """Explicit True or False satisfies the requirement and reaches the lowering."""
    result = evaluate_return(**_tx(), state_facts=FakeTX(example_fact=value))
    assert fake_lowering == [("Married/Joint", value)]
    assert [a.id for a in result.assumptions] == [state_facts.FEDERAL_MEDICARE_WAGES_ID]


@requires_graph
def test_graph_mfj_without_the_fake_fact_is_refused(fake_lowering):
    """The fake is required like a shipped fact, so the tests below rest on it."""
    with pytest.raises(UnsupportedInputError, match=FAKE_FIELD):
        evaluate_return(**_tx())
    assert fake_lowering == []


@requires_graph
def test_graph_fact_is_refused_until_its_lowering_is_wired(fake_lowering, monkeypatch):
    """Without a lowering the fact cannot be honoured: refuse, never ignore."""
    monkeypatch.delitem(graph_backend.FACT_LOWERINGS, ("TX", FAKE_FIELD))
    with pytest.raises(
        UnsupportedInputError, match="not yet computed by the graph backend"
    ):
        evaluate_return(**_tx(), state_facts=FakeTX(example_fact=True))


def test_every_graph_honoured_fact_has_a_lowering():
    """Every field graph declares it honours is wired in the graph backend."""
    for descriptor in state_facts.registered_descriptors():
        if "graph" in descriptor.honoured_by:
            key = (descriptor.state, descriptor.name)
            assert key in state_facts.wired_fact_lowerings(), key


def test_every_graph_lowering_computes_every_value():
    """No lowering is restricted to some values."""
    assert graph_backend.FACT_LOWERING_VALUES == {}


@requires_graph
@pytest.mark.parametrize("year,one,two", [(2024, 1176, 1058), (2025, 1157, 1041)])
def test_oh_lowering_computes_both_supplied_values(engine_calls, year, one, two):
    """Independent archived OH cases 5/5b. Only local taxes remain outside the estimate."""
    for value, expected in [(False, one), (True, two)]:
        result = evaluate_return(
            **_oh(year=year, w2_income=60_000),
            state_facts=OH(spouses_both_have_qualifying_income=value),
        )
        assert result.state_total_tax == expected
        assert [a.id for a in result.assumptions] == [
            state_facts.FEDERAL_MEDICARE_WAGES_ID,
            "oh.local_income_tax",
        ]
    assert engine_calls == ["graph", "graph"]


@requires_graph
@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_graph_batch_with_mfj_row_and_no_fact_is_refused_whole(engine_calls, mode):
    """OH Single + MFJ without the fact: zero engine evaluations."""
    with pytest.raises(UnsupportedInputError, match=OH_FIELD):
        evaluate_returns(
            year=2024,
            state="OH",
            filing_status=["Single", "Married/Joint"],
            w2_income=[60_000.0, 90_000.0] if mode == "zip" else 90_000.0,
            backend="graph",
            mode=mode,
            allow_unvalidated=True,
        )
    assert engine_calls == []


@requires_graph
@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_graph_batch_fact_applies_to_mfj_rows_only(fake_lowering, mode):
    """With the fact, Single rows ignore it by projection; cross and zip alike."""
    frame = evaluate_returns(
        year=2024,
        state="TX",
        filing_status=["Single", "Married/Joint"],
        w2_income=[60_000.0, 90_000.0] if mode == "zip" else 90_000.0,
        backend="graph",
        mode=mode,
        state_facts=FakeTX(example_fact=False),
    )
    assert sorted(fake_lowering) == [("Married/Joint", False)]
    assert frame["state_facts"].to_list() == ['{"example_fact":false,"state":"TX"}'] * 2
    assert [
        [json.loads(item)["id"] for item in row]
        for row in frame["assumptions"].to_list()
    ] == [[state_facts.FEDERAL_MEDICARE_WAGES_ID]] * 2


@requires_graph
def test_late_row_missing_required_fact_refuses_the_whole_batch(engine_calls):
    """A required fact absent only in the last row: nothing evaluates."""
    with pytest.raises(UnsupportedInputError, match=OH_FIELD):
        evaluate_returns(
            year=2024,
            state=["TX", None, "CA", "OH"],
            filing_status=["Single", "Single", "Single", "Married/Joint"],
            w2_income=[50_000.0, 60_000.0, 70_000.0, 80_000.0],
            backend="graph",
            mode="zip",
            allow_unvalidated=True,
        )
    assert engine_calls == []


@requires_graph
@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_routed_oh_mfj_needs_no_fact():
    """The OTS path has no graph requirement; the default goes to graph and has it."""
    args = _oh()
    del args["backend"], args["allow_unvalidated"]
    assert evaluate_return(**(args | {"backend": "ots"})).state_total_tax >= 0
    with pytest.raises(UnsupportedInputError, match=OH_FIELD):
        evaluate_return(**args)


@pytest.mark.parametrize("value", [True, False])
@pytest.mark.without_ots
def test_ots_routed_oh_with_a_fact_is_refused_not_rerouted(engine_calls, value):
    """OTS cannot honour the OH fact: capability error, no fallback to graph.

    The public route refuses OTS for 2024 outright; the tests' OTS catalog,
    where OTS maps 2024, gives the capability error.
    """
    facts = OH(spouses_both_have_qualifying_income=value)
    with pytest.raises(UnsupportedReturnError) as refusal:
        tenforty.evaluate_return(**_oh(backend="ots"), state_facts=facts)
    assert refusal.value.code == "graph_only_year"
    with (
        use_ots_catalog(REFERENCE_OTS),
        pytest.raises(UnsupportedInputError, match="never change which backend"),
    ):
        tenforty.evaluate_return(**_oh(backend="ots"), state_facts=facts)
    assert engine_calls == []


@pytest.mark.parametrize("value", [False, True])
@pytest.mark.without_ots
def test_ots_error_names_graph_for_both_computed_values(value):
    """Graph computes both supplied values; OTS computes neither.

    OH is in graph scope, so the remedy needs no opt-in.
    """
    with (
        use_ots_catalog(REFERENCE_OTS),
        pytest.raises(UnsupportedInputError) as refusal,
    ):
        tenforty.evaluate_return(
            **_oh(backend="ots"),
            state_facts=OH(spouses_both_have_qualifying_income=value),
        )
    assert "backend='graph' does" in str(refusal.value)


@requires_graph
def test_auto_oh_mfj_requires_the_fact():
    """Auto computes OH on graph, so it needs the joint-credit fact."""
    with pytest.raises(UnsupportedInputError, match=OH_FIELD):
        evaluate_return(**_oh(backend="auto"))


@requires_graph
def test_graph_error_for_uncomputed_value_names_no_other_backend(
    fake_lowering, monkeypatch
):
    """A restricted lowering cannot send the caller to an incapable backend."""
    monkeypatch.setitem(
        graph_backend.FACT_LOWERING_VALUES, ("TX", FAKE_FIELD), frozenset({False})
    )
    monkeypatch.setitem(
        graph_backend.FACT_LOWERING_PENDING,
        ("TX", FAKE_FIELD),
        "tenforty-example-pending",
    )
    with pytest.raises(UnsupportedInputError) as refusal:
        evaluate_return(**_tx(), state_facts=FakeTX(example_fact=True))
    message = str(refusal.value)
    assert "not yet computed by the graph backend" in message
    assert "backend='ots'" not in message
    assert "no backend computes it yet" in message and "tenforty-" not in message


@pytest.mark.requires_ots
def test_no_rows_and_no_facts_is_the_normal_empty_frame():
    """No required row exists in an empty batch."""
    frame = evaluate_returns(year=2024, w2_income=[], backend="ots")
    assert frame.height == 0
    assert frame.schema == core.BATCH_SCHEMA


def test_supplied_facts_with_no_rows_are_refused():
    """A nonempty fact set needs an applicable row."""
    with pytest.raises(UnsupportedInputError):
        evaluate_returns(
            year=2024,
            state="OH",
            filing_status="Married/Joint",
            w2_income=[],
            backend="graph",
            state_facts=OH(spouses_both_have_qualifying_income=True),
            allow_unvalidated=True,
        )


# --- Projection rule ------------------------------------------------------------


def test_a_model_for_a_state_no_row_has_is_refused():
    """The discriminator must match a requested state."""
    with pytest.raises(UnsupportedInputError, match="OH"):
        evaluate_return(
            year=2024,
            state="CA",
            filing_status="Married/Joint",
            w2_income=90_000,
            backend="ots",
            state_facts=OH(spouses_both_have_qualifying_income=True),
        )


@requires_graph
def test_a_matching_row_in_a_year_without_the_field_is_refused():
    """Years are strict per matching row, whatever that row's status."""
    with pytest.raises(UnsupportedInputError, match="2023"):
        evaluate_returns(
            year=[2023, 2024],
            state="OH",
            filing_status="Single",
            w2_income=50_000.0,
            backend="auto",
            state_facts=OH(spouses_both_have_qualifying_income=True),
        )


@requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_a_status_inapplicable_fact_refusal_names_its_path(year):
    """The refusal carries the code and identifier the Rust preparer reports."""
    with pytest.raises(UnsupportedInputError) as refusal:
        evaluate_return(
            **{**_oh("Single"), "year": year},
            state_facts=OH(spouses_both_have_qualifying_income=True),
        )
    assert str(refusal.value) == (
        "state_facts.OH.spouses_both_have_qualifying_income applies only to "
        "Married/Joint returns; no requested OH return has that filing status. "
        f'Next: tf.guide(year={year}, state="OH")'
    )
    assert refusal.value.code == "unsupported_input"
    assert refusal.value.identifier == f"state_facts.OH.{OH_FIELD}"
    assert refusal.value.details == {}


@requires_graph
def test_a_year_inapplicable_fact_refusal_names_its_path():
    """A field absent from a requested year is refused with the same code."""
    with pytest.raises(UnsupportedInputError) as refusal:
        evaluate_returns(
            year=[2023, 2024],
            state="OH",
            filing_status="Single",
            w2_income=50_000.0,
            backend="auto",
            state_facts=OH(spouses_both_have_qualifying_income=True),
        )
    assert str(refusal.value) == (
        "state_facts.OH.spouses_both_have_qualifying_income exists for "
        "2024, 2025, not 2023. Next: tf.guide()"
    )
    assert refusal.value.code == "unsupported_input"
    assert refusal.value.identifier == f"state_facts.OH.{OH_FIELD}"
    assert refusal.value.details == {}


@requires_graph
def test_a_matching_row_in_a_year_without_a_lowered_field_is_refused(fake_lowering):
    """The same rule for a fact with a lowering: no row reaches it."""
    with pytest.raises(UnsupportedInputError, match="2023"):
        evaluate_returns(
            year=[2023, 2024],
            state="TX",
            filing_status="Single",
            w2_income=50_000.0,
            backend="auto",
            state_facts=FakeTX(example_fact=True),
        )
    assert fake_lowering == []


@requires_graph
def test_mixed_engine_batch_checks_capability_per_active_row(engine_calls):
    """An OTS-routed MFJ row with the fact is refused even beside graph rows."""
    with pytest.raises(UnsupportedInputError):
        evaluate_returns(
            year=2024,
            state=["TX", "OH"],
            filing_status="Married/Joint",
            w2_income=[50_000.0, 60_000.0],
            backend="ots",
            mode="zip",
            state_facts=OH(spouses_both_have_qualifying_income=True),
        )
    assert engine_calls == []


@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
def test_contract_errors_ignore_on_error(on_error):
    """Preflight refusals are never turned into NaN rows or warnings."""
    with pytest.raises(UnsupportedInputError):
        evaluate_returns(
            year=2024,
            state="OH",
            filing_status="Married/Joint",
            w2_income=[50_000.0],
            backend="graph",
            on_error=on_error,
            allow_unvalidated=True,
        )


@requires_graph
def test_derivatives_require_the_fact_and_hold_it_fixed():
    """marginal_rate refuses OH MFJ without the fact and accepts it with one.

    eitc_eligible=False settles the Ohio earned income credit, which a
    derivative never takes as 0 while undetermined.
    """
    with pytest.raises(UnsupportedInputError, match=OH_FIELD):
        tenforty.marginal_rate(
            year=2024,
            state="OH",
            filing_status="Married/Joint",
            w2_income=90_000,
            eitc_eligible=False,
            allow_unvalidated=True,
        )
    rate = tenforty.marginal_rate(
        year=2024,
        state="OH",
        filing_status="Married/Joint",
        w2_income=90_000,
        eitc_eligible=False,
        state_facts=OH(spouses_both_have_qualifying_income=True),
        allow_unvalidated=True,
    )
    assert math.isfinite(rate)


@requires_graph
def test_derivatives_pass_the_fact_to_its_lowering(fake_lowering):
    """marginal_rate refuses without the fact and lowers it once with one."""
    args = {key: value for key, value in _tx().items() if key != "backend"}
    with pytest.raises(UnsupportedInputError, match=FAKE_FIELD):
        tenforty.marginal_rate(**args)
    rate = tenforty.marginal_rate(**args, state_facts=FakeTX(example_fact=True))
    assert math.isfinite(rate)
    assert fake_lowering == [("Married/Joint", True)]


# --- Assumption records ----------------------------------------------------------


def _ma_convention():
    return next(c for c in state_facts._CONVENTIONS if c.id == MA_ONE_EARNER)


def _ma_args(backend, status="Married/Joint"):
    return {
        "year": 2024,
        "state": "MA",
        "filing_status": status,
        "w2_income": 90_000,
        "backend": backend,
        "allow_unvalidated": True,
    }


@pytest.mark.parametrize(
    "backend",
    [
        pytest.param("ots", marks=pytest.mark.requires_ots),
        pytest.param("graph", marks=requires_graph),
    ],
)
@pytest.mark.requires_ots_reference
def test_ma_joint_return_reports_the_one_earner_convention(backend):
    """Each engine that makes the reading reports it, matching the inventory."""
    convention = _ma_convention()
    assert backend in convention.engines
    records = evaluate_return(**_ma_args(backend)).assumptions
    (record,) = [record for record in records if record.id == MA_ONE_EARNER]
    assert record.state == "MA"
    assert record.input_path is None
    assert record.value == convention.value
    assert record.text == convention.text


MA_LINE_IDS = (
    state_facts.MA_RENTAL_DEDUCTION_ID,
    state_facts.MA_FEDERAL_WAGES_ID,
)


@pytest.mark.parametrize(
    "backend",
    [
        pytest.param("ots", marks=pytest.mark.requires_ots),
        pytest.param("graph", marks=requires_graph),
    ],
)
@pytest.mark.parametrize("status", ["Single", "Married/Sep", "Head_of_House"])
@pytest.mark.requires_ots_reference
def test_ma_non_joint_returns_report_only_wages_and_rent(backend, status):
    """No one-earner record off a joint return; wages and rent are reported."""
    records = evaluate_return(**_ma_args(backend, status)).assumptions
    status_records = {
        "Single": (),
        "Married/Sep": ("federal.form_1040.line_12e.spouse_not_itemizing",),
        "Head_of_House": ("federal.form_1040.filing_status.head_of_household",),
    }
    assert tuple(record.id for record in records) == (
        *status_records[status],
        state_facts.FEDERAL_MEDICARE_WAGES_ID,
        *MA_LINE_IDS,
    )


@pytest.mark.parametrize(
    "backend",
    [
        pytest.param("ots", marks=pytest.mark.requires_ots),
        pytest.param("graph", marks=requires_graph),
    ],
)
@pytest.mark.requires_ots_reference
def test_ma_batch_rows_carry_the_full_record_as_json(backend):
    """The batch column holds the complete record, decodable to the scalar one."""
    frame = evaluate_returns(
        year=2024,
        state="MA",
        filing_status=["Single", "Married/Joint"],
        w2_income=90_000.0,
        backend=backend,
        allow_unvalidated=True,
    )
    single, joint = frame["assumptions"].to_list()
    assert [Assumption.from_json(encoded).id for encoded in single] == [
        state_facts.FEDERAL_MEDICARE_WAGES_ID,
        *MA_LINE_IDS,
    ]
    scalar = evaluate_return(**_ma_args(backend)).assumptions
    assert [Assumption.from_json(encoded) for encoded in joint] == list(scalar)
    assert [json.loads(encoded) for encoded in joint] == [
        record.model_dump() for record in scalar
    ]


@requires_graph
def test_ma_graph_reports_nothing_once_the_facts_are_given():
    """Wages, rent and charity are reported only while their facts are absent."""
    result = evaluate_return(
        **_ma_args("graph", "Single"),
        federal_itemized=FederalItemized(regular_tax=20_000.0, amt=20_000.0),
        state_facts=state_facts.MA(
            state_wages=90_000, rent_paid=0, charitable_deduction=0
        ),
    )
    assert [a.id for a in result.assumptions] == [state_facts.FEDERAL_MEDICARE_WAGES_ID]


@pytest.mark.parametrize(
    "backend",
    [
        pytest.param("ots", marks=pytest.mark.requires_ots),
        pytest.param("graph", marks=requires_graph),
    ],
)
@pytest.mark.requires_ots_reference
def test_ma_federal_itemized_amount_reports_no_charitable_deduction(backend):
    """A federal itemized amount may hold contributions Schedule Y line 9c takes."""
    records = evaluate_return(
        **_ma_args(backend, "Single"),
        federal_itemized=FederalItemized(regular_tax=20_000.0, amt=20_000.0),
    ).assumptions
    (record,) = [r for r in records if r.id == state_facts.MA_CHARITABLE_ID]
    assert record.input_path == "state_facts.MA.charitable_deduction"
    assert record.value == 0
    assert "charitable_deduction" in record.text


@pytest.mark.parametrize(
    "backend",
    [
        pytest.param("ots", marks=pytest.mark.requires_ots),
        pytest.param("graph", marks=requires_graph),
    ],
)
@pytest.mark.requires_ots_reference
def test_ma_interest_reports_us_obligation_interest_as_taxed(backend):
    """Schedule B line 6a excludes U.S. interest no input separates."""
    records = evaluate_return(
        **_ma_args(backend, "Single"), taxable_interest=1_000.0
    ).assumptions
    (record,) = [r for r in records if r.id == state_facts.MA_US_INTEREST_ID]
    assert record.value == "taxed"
    assert "tenforty-" not in record.text


@pytest.mark.requires_ots
def test_ma_ots_reports_rent_even_when_graph_would_take_it():
    """OTS takes no MA facts, so a 2023 OTS return reports wages and rent."""
    records = evaluate_return(
        year=2023, state="MA", filing_status="Single", w2_income=50_000
    ).assumptions
    assert tuple(record.id for record in records) == MA_LINE_IDS


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_federal_and_other_states_report_nothing():
    """No records outside the inventory's scope.

    California reports its wage and renter's-credit readings on OTS too
    (tests/ca_540_graph_test.py), so it is no longer a silent state. Ohio
    reports the joint filing credit OTS leaves out (tests/oh_no_surprises_test.py).
    """
    for state in (None, "VA"):
        result = evaluate_return(
            year=2024,
            state=state,
            filing_status="Married/Joint",
            w2_income=90_000,
            backend="ots",
        )
        assert [a.id for a in result.assumptions] == [
            state_facts.FEDERAL_MEDICARE_WAGES_ID
        ]


def test_records_are_sorted_and_unique():
    """Deterministic emission from the inventory."""
    ids = [convention.id for convention in state_facts._CONVENTIONS]
    assert ids == sorted(set(ids))


def test_assumption_json_round_trips_and_is_canonical():
    """Canonical JSON: sorted keys, compact, no NaN; ids and values are semantic."""
    record = Assumption(
        id="x.y", state="MA", input_path=None, value="all_wages_to_filer", text="t"
    )
    encoded = record.to_json()
    assert encoded == (
        '{"id":"x.y","input_path":null,"state":"MA","text":"t",'
        '"value":"all_wages_to_filer"}'
    )
    assert Assumption.from_json(encoded) == record
    with pytest.raises(ValidationError):
        Assumption(id="x", state=None, input_path=None, value={"a": 1}, text="t")


def test_assumption_record_fields_are_pinned():
    """Field names and nullability are the v1 contract."""
    fields = Assumption.model_fields
    assert list(fields) == ["id", "state", "input_path", "value", "text"]
    assert all(field.is_required() for field in fields.values())
    assert fields["state"].annotation == str | None
    assert fields["input_path"].annotation == str | None


# --- Failure and field sets --------------------------------------------------------


def test_output_field_sets_are_exhaustive_and_disjoint():
    """A numeric field cannot vanish from the handwritten set."""
    numeric, metadata = set(NUMERIC_OUTPUT_FIELDS), set(METADATA_OUTPUT_FIELDS)
    assert numeric | metadata == set(InterpretedTaxReturn.model_fields)
    assert not numeric & metadata
    assert metadata == {"assumptions"}


def test_failed_return_has_nan_numbers_and_null_metadata():
    """failed(): NaN for numbers, None for assumptions, never ()."""
    failed = InterpretedTaxReturn.failed()
    assert all(math.isnan(getattr(failed, name)) for name in NUMERIC_OUTPUT_FIELDS)
    assert failed.assumptions is None


@pytest.mark.requires_ots
def test_failed_batch_row_has_null_assumptions_and_keeps_its_echo(monkeypatch):
    """A failed row: NaN outputs, null assumptions, input echo intact."""

    def fail(*args, **kwargs):
        raise RuntimeError("boom")

    monkeypatch.setattr(core, "evaluate_natural_input_form", fail)
    with pytest.warns(RuntimeWarning):
        frame = evaluate_returns(
            year=2024,
            state="MA",
            filing_status="Married/Joint",
            w2_income=[90_000.0],
            backend="ots",
            on_error="warn",
        )
    row = frame.row(0, named=True)
    assert row["assumptions"] is None
    assert row["w2_income"] == 90_000.0
    assert math.isnan(row["total_tax"])


def test_batch_schema_appends_the_metadata_columns():
    """state_facts echoes in signature order; assumptions follows the outputs."""
    names = list(core.BATCH_SCHEMA)
    assert core.BATCH_SCHEMA["state_facts"] == pl.String
    assert core.BATCH_SCHEMA["assumptions"] == pl.List(pl.String)
    assert names[-1] == "assumptions"
    assert names.index("state_facts") < names.index("total_tax")


# --- Discovery and inventory -----------------------------------------------------


def test_available_describes_the_oh_fact():
    """Static discovery: requiredness, capability, no convention."""
    descriptors = {fact.name: fact for fact in state_facts.available("OH", 2024)}
    assert set(descriptors) == {
        "other_business_income",
        OH_FIELD,
        "retirement_income",
        "taxable_exempt_interest",
        "taxable_other_income",
    }
    descriptor = descriptors[OH_FIELD]
    assert descriptor.name == OH_FIELD
    assert descriptor.input_path == f"state_facts.OH.{OH_FIELD}"
    assert descriptor.value_type == "boolean"
    assert descriptor.statuses == ("Married/Joint",)
    assert descriptor.years == (2024, 2025)
    assert descriptor.convention is None
    assert descriptor.honoured_by == ("graph",)
    assert descriptor.required_by == ("graph",)
    assert "5747.05" in descriptor.source
    assert descriptor.supported_values == (("graph", None),)
    assert descriptor.pending is None
    assert descriptor.computes("graph", False)
    assert descriptor.computes("graph", True)
    assert not descriptor.computes("ots", False)
    assert descriptor.engines_computing(True) == ("graph",)
    assert descriptor.engines_computing(False) == ("graph",)


def test_discovery_follows_the_preflight_registry(fake_lowering, monkeypatch):
    """A restricted lowering is reported with its supported values and reason."""
    monkeypatch.setitem(
        graph_backend.FACT_LOWERING_VALUES, ("TX", FAKE_FIELD), frozenset({False})
    )
    monkeypatch.setitem(
        graph_backend.FACT_LOWERING_PENDING,
        ("TX", FAKE_FIELD),
        "tenforty-example-pending",
    )
    (descriptor,) = state_facts.available("TX", 2025)
    assert descriptor.supported_values == (("graph", (False,)),)
    assert descriptor.pending == "tenforty-example-pending"
    assert descriptor.engines_computing(True) == ()


def test_assumption_values_must_be_finite():
    """A JSON scalar has no NaN or infinity."""
    for bad in (math.nan, math.inf):
        with pytest.raises(ValidationError):
            Assumption(id="x", state=None, input_path=None, value=bad, text="t")


def test_available_is_empty_for_a_recognised_return_without_facts():
    """A known state/year with no facts gives ()."""
    assert state_facts.available("TX", 2024) == ()
    assert state_facts.available("OH", 2023) == ()


@pytest.mark.parametrize(("state", "year"), [("ZZ", 2024), ("OH", 1999)])
def test_available_validates_state_and_year(state, year):
    """Unknown state or year is an input error, as elsewhere."""
    with pytest.raises(ValueError):
        state_facts.available(state, year)


def test_every_default_has_an_explicit_category():
    """Defaults are inventory decisions: baseline, required or transition."""
    decisions = {d.subject: d for d in state_facts.DEFAULT_INVENTORY}
    for descriptor in state_facts.registered_descriptors():
        decision = decisions[descriptor.input_path]
        assert decision.category == (
            "required" if descriptor.required_by else "baseline"
        )
        assert descriptor.convention is None
    for convention in state_facts._CONVENTIONS:
        decision = decisions[convention.id]
        assert decision.category == "transition"
        assert convention.input_path is None
        assert convention.future_input in {
            "tenforty-r6ap",
            "tenforty-s48h.96",
            "tenforty-s48h.98",
        }
    baselines = {d.subject for d in decisions.values() if d.category == "baseline"}
    assert {
        "filer_65_or_older",
        "spouse_65_or_older",
        "filer_blind",
        "spouse_blind",
        "full_year_resident",
        "filer_claimable_as_dependent",
        "spouse_claimable_as_dependent",
    } <= baselines
    assert "tax_exempt_interest" in baselines
    assert decisions["num_eitc_children"].category == "required"
    assert decisions["eitc_eligible"].category == "required"
    for decision in decisions.values():
        assert decision.category in {"baseline", "required", "transition"}
        assert decision.note


@requires_graph
def test_derivatives_never_select_metadata_as_an_output():
    """Assumptions is metadata, not a differentiable output."""
    with pytest.raises(ValueError):
        tenforty.marginal_rate(year=2024, w2_income=50_000, output="assumptions")


def test_dir_shows_only_the_public_surface():
    """dir() lists the state classes and public helpers, not imports."""
    from tenforty import state_facts

    shown = dir(state_facts)
    assert {"CA", "OH", "NY", "StateFacts", "available"} <= set(shown)
    assert set(state_facts.MODELS) <= set(shown)
    assert "BaseModel" not in shown
    assert "ClassVar" not in shown
    assert "CA_AMT_ID" not in shown


def test_internal_names_stay_importable_despite_dir():
    """Hiding names from dir() must not stop internal imports."""
    from tenforty.state_facts import CA_AMT_ID, MODELS, BaseModel, FactRow, Fraction

    assert CA_AMT_ID and MODELS and BaseModel and Fraction and FactRow


@requires_graph
@pytest.mark.parametrize(
    ("state", "inputs", "field"),
    [
        ("AZ", {"state_and_local_taxes": 10_000.0}, "itemized_deductions"),
        ("AZ", {"schedule_1_income": 1_000.0}, "taxable_other_income"),
        ("NC", {"tax_exempt_interest": 1_000.0}, "taxable_exempt_interest"),
        ("OR", {"state_and_local_taxes": 10_000.0}, "itemized_deductions"),
        ("VA", {"state_and_local_taxes": 10_000.0}, "itemized_deductions"),
    ],
)
def test_required_fact_message_shows_how_to_write_the_fact(state, inputs, field):
    """The remedy is spelled as the caller writes it, not as a dotted path."""
    with pytest.raises(UnsupportedInputError) as refusal:
        evaluate_return(year=2025, state=state, w2_income=200_000, **inputs)
    assert refusal.value.identifier == f"state_facts.{state}.{field}"
    assert f"state_facts=tenforty.state_facts.{state}({field}=...)" in str(
        refusal.value
    )


@pytest.mark.parametrize(
    ("year", "backend"),
    [
        pytest.param(2021, "ots", marks=pytest.mark.requires_ots),
        pytest.param(2022, "ots", marks=pytest.mark.requires_ots),
        pytest.param(2024, "graph", marks=pytest.mark.requires_graph),
        pytest.param(2025, "ots", marks=pytest.mark.requires_ots),
        pytest.param(2025, "auto", marks=pytest.mark.requires_graph),
    ],
)
def test_washington_capital_gains_excise_disclosure(year, backend):
    """Expose the excise-tax omission on scalar and batch results."""
    jurisdiction_and_gain = [
        ("WA", 1_500_000),
        ("WA", 1),
        ("WA", 0),
        ("WA", -1),
        ("FL", 1_500_000),
    ]
    assumption_id = "wa.capital_gains_excise_tax_not_included"
    for state, gain in jurisdiction_and_gain:
        result = evaluate_return(
            year=year,
            backend=backend,
            state=state,
            w2_income=60_000,
            long_term_capital_gains=gain,
        )
        assert result.state_total_tax == 0
        assert result.total_tax == result.federal_total_tax
        notices = [
            record for record in result.assumptions if record.id == assumption_id
        ]
        assert len(notices) == (year >= 2022 and state == "WA" and gain > 0)

    batch = evaluate_returns(
        year=year,
        backend=backend,
        mode="zip",
        w2_income=60_000,
        state=[state for state, _ in jurisdiction_and_gain],
        long_term_capital_gains=[gain for _, gain in jurisdiction_and_gain],
    )
    assert batch["state_total_tax"].to_list() == [0] * len(jurisdiction_and_gain)
    for (state, gain), records in zip(
        jurisdiction_and_gain, batch["assumptions"], strict=True
    ):
        ids = {json.loads(record)["id"] for record in records}
        assert (assumption_id in ids) == (year >= 2022 and state == "WA" and gain > 0)

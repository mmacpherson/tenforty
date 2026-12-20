"""Exact solve review findings (#554): public-field units, routing, precedence.

- The target and the replay are in the requested public field's units: the
  bracket percentages are the rate node times 100, as evaluate_return reports
  them; fields that are not a scaled sum of nodes are refused, typed.
- Every natural amount axis of an in-scope state goes to the exact solve or
  raises a typed refusal; the float solver serves only the stated exceptions.
- MS joint: wrong facts are reported before the ownership refusal.

Expected values are round trips through public evaluation, or follow from the
inputs alone (a tax of zero, a bracket percentage that no rate schedule has).
"""

import math
from fractions import Fraction

import pytest

import tenforty
from tenforty import (
    GraphInputError,
    GraphRuntimeError,
    GraphSolverError,
    UnsupportedInputError,
    UnsupportedReturnError,
    evaluate_return,
    solve_for_income,
    state_facts,
)
from tenforty.backends.graph import GraphBackend
from tenforty.graph_scope import IN_SCOPE
from tenforty.models import TaxReturnInput

from .fixtures.required_facts import credit_neutral_facts

pytestmark = pytest.mark.requires_graph


def _within(observed: float, target: float) -> bool:
    slack = Fraction(math.ulp(observed))
    return abs(Fraction(observed) - Fraction(repr(target))) <= (
        Fraction(tenforty.SOLVE_TOLERANCE) + slack
    )


@pytest.fixture
def routes(monkeypatch):
    """Record which engine each solve ran on."""
    seen = []
    exact, floating = GraphBackend._exact_solve, GraphBackend._float_solve

    def record_exact(self, *args, **kwargs):
        seen.append("exact")
        return exact(self, *args, **kwargs)

    def record_float(self, *args, **kwargs):
        seen.append("float")
        return floating(self, *args, **kwargs)

    monkeypatch.setattr(GraphBackend, "_exact_solve", record_exact)
    monkeypatch.setattr(GraphBackend, "_float_solve", record_float)
    return seen


BRACKETS = [
    pytest.param(None, "federal_tax_bracket", id="federal"),
    pytest.param("CA", "state_tax_bracket", id="CA"),
    pytest.param("NY", "state_tax_bracket", id="NY"),
]


@pytest.mark.parametrize(("state", "field"), BRACKETS)
def test_bracket_percentage_round_trips_in_public_units(state, field):
    """A bracket percentage observed publicly is reached, read back publicly."""
    kw = {"year": 2025, "state": state, "filing_status": "Single"}
    kw["eitc_eligible"] = False
    target = getattr(evaluate_return(backend="graph", **kw, w2_income=180_000), field)
    assert target > 1  # a percentage, not a fraction
    solved = solve_for_income(target_tax=target, **kw, w2_income=30_000, output=field)
    public = getattr(evaluate_return(backend="graph", **kw, w2_income=solved), field)
    assert _within(public, target)


def test_a_fractional_target_is_not_a_percentage():
    """The review's witness: 0.06 percent is no CA bracket, so no input meets it."""
    kw = {"year": 2025, "state": "CA", "w2_income": 50_000, "eitc_eligible": False}
    with pytest.raises(GraphSolverError):
        solve_for_income(0.06, **kw, output="state_tax_bracket")


@pytest.mark.parametrize(
    ("state", "field"),
    [
        pytest.param(None, "federal_effective_tax_rate", id="federal-effective"),
        pytest.param("CA", "state_effective_tax_rate", id="state-effective"),
        pytest.param(None, "federal_income_tax", id="federal-income-tax"),
    ],
)
def test_a_field_that_is_not_a_scaled_sum_is_refused(state, field):
    """A ratio or a mixed-sign combination of lines has no exact solve; say so."""
    kw = {"year": 2025, "state": state, "filing_status": "Single"}
    with pytest.raises(GraphInputError) as refused:
        solve_for_income(
            10.0, **kw, eitc_eligible=False, w2_income=50_000, output=field
        )
    assert refused.value.code == "invalid_config"
    assert field in str(refused.value)


def test_the_replay_reads_the_public_field(monkeypatch):
    """The replay compares the field evaluate_return reports, not raw nodes."""
    from tenforty.models import InterpretedTaxReturn

    original = GraphBackend.evaluate

    def shifted(self, tax_input, **kwargs):
        result = original(self, tax_input, **kwargs)
        data = result.model_dump() | {"federal_tax_bracket": 99.0}
        return InterpretedTaxReturn(**data)

    monkeypatch.setattr(GraphBackend, "evaluate", shifted)
    kw = {"year": 2025, "filing_status": "Single", "eitc_eligible": False}
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(24.0, **kw, w2_income=120_000, output="federal_tax_bracket")
    assert raised.value.code == "replay_mismatch"


def _natural_axes() -> list[str]:
    return [
        name
        for name, field in TaxReturnInput.model_fields.items()
        if field.annotation is float
    ]


ROUTE_CASES = [
    pytest.param(state.value, axis, id=f"{state.value}-{axis}")
    for state, year in sorted(IN_SCOPE, key=lambda item: item[0].value)
    if year == 2025
    for axis in _natural_axes()
] + [pytest.param(None, axis, id=f"federal-{axis}") for axis in _natural_axes()]


@pytest.mark.parametrize(("state", "axis"), ROUTE_CASES)
def test_every_natural_axis_in_scope_goes_exact_or_refuses_typed(routes, state, axis):
    """No in-scope natural amount solve reaches the float solver."""
    kw = {
        "year": 2025,
        "state": state,
        "filing_status": "Single",
        "eitc_eligible": False,
        "w2_income": 50_000.0,
        "state_facts": credit_neutral_facts(state, "Single"),
    }
    output = "total_tax"
    try:
        target = evaluate_return(backend="graph", **kw).total_tax
        solved = solve_for_income(
            target_tax=target, **kw, for_input=axis, output=output
        )
    except (GraphRuntimeError, UnsupportedReturnError) as typed:
        assert "float" not in routes, typed
        return
    assert routes == ["exact"]
    public = evaluate_return(backend="graph", **(kw | {axis: solved})).total_tax
    assert _within(public, target)


def test_state_only_natural_solves_exactly(routes):
    """IN dependent exemptions: zero Indiana tax is reached on the exact path.

    Exemptions are subtracted from Indiana AGI, so a large enough amount leaves
    no Indiana income tax (county tax is zero with county code 0).
    """
    kw = {
        "year": 2025,
        "state": "IN",
        "filing_status": "Single",
        "eitc_eligible": False,
        "w2_income": 50_000.0,
        "state_facts": state_facts.IN(county_code=0),
    }
    solved = solve_for_income(
        0.0, **kw, for_input="dependent_exemptions", output="state_total_tax"
    )
    assert routes == ["exact"]
    assert solved > 0
    public = evaluate_return(backend="graph", **kw, dependent_exemptions=solved)
    assert public.state_total_tax == 0.0


def test_ms_joint_wrong_facts_are_reported_before_ownership():
    """Unchanged precedence: an inconsistent AGI split is refused first."""
    with pytest.raises(UnsupportedInputError) as refused:
        solve_for_income(
            1000.0,
            year=2025,
            state="MS",
            filing_status="Married/Joint",
            w2_income=50_000.0,
            eitc_eligible=False,
            state_facts=state_facts.MS(
                taxpayer_adjusted_gross_income=1, spouse_adjusted_gross_income=0
            ),
            output="state_total_tax",
            allow_unvalidated=True,
        )
    assert refused.value.code == "invariant_failed"
    assert refused.value.identifier == "ms_agi_fact_consistency"


@pytest.mark.parametrize(
    "kw",
    [
        pytest.param({"for_input": "L1a_wages"}, id="line-alias"),
        pytest.param({"for_input": "us_1040_L1a_wages"}, id="raw-node"),
        pytest.param({"state": "AL", "allow_unvalidated": True}, id="undeclared"),
    ],
)
def test_the_stated_exceptions_use_the_float_solver(routes, kw):
    """Line aliases, raw nodes and undeclared states: the only float routes."""
    base = {"year": 2025, "filing_status": "Single", "eitc_eligible": False}
    base |= kw
    output = base.pop("output", "total_tax")
    for_input = base.pop("for_input", "w2_income")
    target = getattr(
        evaluate_return(backend="graph", **base, w2_income=400_000), output
    )
    solve_for_income(
        target, **base, w2_income=250_000, for_input=for_input, output=output
    )
    assert routes == ["float"]


@pytest.mark.parametrize("target", [math.inf, -math.inf, math.nan])
def test_a_nonfinite_target_is_a_typed_input_error(target):
    """The target must be finite; the error names it in the caller's terms."""
    with pytest.raises(GraphInputError) as refused:
        solve_for_income(target_tax=target, year=2025, filing_status="Single")
    assert refused.value.code == "nonfinite_input"
    assert "target_tax" in str(refused.value)
    assert "private" not in str(refused.value).lower()


def test_an_unknown_output_is_named_with_what_is_accepted():
    """An output name that resolves to nothing is refused before solving."""
    with pytest.raises(GraphInputError) as refused:
        solve_for_income(
            target_tax=1000.0,
            year=2025,
            filing_status="Single",
            for_input="w2_income",
            output="not_a_real_output",
        )
    assert refused.value.code == "unknown_output"
    message = str(refused.value)
    assert "not_a_real_output" in message
    assert "total_tax" in message
    assert "Solver failed" not in message


def test_an_unknown_input_is_named_with_what_is_accepted():
    """An input name that is no field, line or node is refused before solving."""
    with pytest.raises(GraphInputError) as refused:
        solve_for_income(
            target_tax=1000.0,
            year=2025,
            filing_status="Single",
            for_input="not_a_real_input",
        )
    assert refused.value.code == "unknown_input"
    message = str(refused.value)
    assert "not_a_real_input" in message
    assert "w2_income" in message


def test_native_refusals_never_read_solver_failed():
    """A native solver refusal on the public path carries a readable message."""
    with pytest.raises(GraphInputError) as refused:
        solve_for_income(
            100.0,
            year=2025,
            state="CA",
            w2_income=50_000.0,
            eitc_eligible=False,
            for_input="dependent_exemptions",
        )
    assert "Solver failed" not in str(refused.value)


@pytest.mark.parametrize("state", [None, "CA"])
def test_an_altered_graph_is_refused_after_the_shipped_one_is_cached(
    monkeypatch, state
):
    """The per-process graph cache is keyed by the exact shipped bytes.

    A solve first loads (and caches) the shipped graph. The same native
    request with altered graph text must not reuse it: a state row is refused
    by the manifest check, and a federal row whose graph claims another form
    is refused when that altered graph is loaded on its own.
    """
    from tenforty import _exact_federal_qa as qa

    captured = {}
    original = qa._native

    def capture():
        native = original()

        def call(graph, request):
            captured["graph"], captured["request"] = graph, request
            return native(graph, request)

        return call

    monkeypatch.setattr(qa, "_native", capture)
    kw = {"year": 2025, "state": state, "filing_status": "Single"}
    kw |= {"eitc_eligible": False, "w2_income": 60_000.0}
    target = evaluate_return(backend="graph", **kw).total_tax
    assert solve_for_income(target, **kw) == 60_000.0

    native = original()
    shipped, request = captured["graph"], captured["request"]
    assert native(shipped, request)
    altered = shipped.replace('"form_id":"resolved"', '"form_id":"altered"', 1)
    assert altered != shipped
    with pytest.raises(GraphInputError) as refused:
        native(altered, request)
    assert refused.value.code == "invalid_config"


def _typed(error: BaseException) -> bool:
    return isinstance(error, (GraphRuntimeError, UnsupportedReturnError)) and bool(
        getattr(error, "code", None)
    )


_OUTPUT_NAMES = sorted(
    {
        name
        for name in __import__(
            "tenforty.models", fromlist=["InterpretedTaxReturn"]
        ).InterpretedTaxReturn.model_fields
        if name.startswith(("federal_", "state_")) or name == "total_tax"
    }
    | {"state_not_a_real_output", "federal_not_a_real_output", "not_a_real_output"}
)
_SWEEP_STATES = [None, "CA", "TX"]


@pytest.mark.parametrize("state", _SWEEP_STATES)
@pytest.mark.parametrize("output", _OUTPUT_NAMES)
def test_every_output_name_solves_or_refuses_typed(state, output):
    """Real and invented output names, with a form, a no-tax state and none."""
    kw = {"year": 2025, "state": state, "filing_status": "Single"}
    kw |= {"eitc_eligible": False, "w2_income": 60_000.0}
    try:
        solve_for_income(1000.0, **kw, output=output)
    except Exception as error:
        assert _typed(error), repr(error)


@pytest.mark.parametrize("state", _SWEEP_STATES)
@pytest.mark.parametrize(
    "axis",
    sorted(
        {*TaxReturnInput.model_fields, "not_a_real_input", "federal_itemized.amt"}
        | {"L1a_wages", "us_1040_L1a_wages", "us_1040_not_a_line"}
    ),
)
def test_every_input_name_solves_or_refuses_typed(state, axis):
    """Every field of the return, plus aliases and invented names, as for_input."""
    kw = {"year": 2025, "state": state, "filing_status": "Single"}
    kw |= {"eitc_eligible": False, "w2_income": 60_000.0}
    target = evaluate_return(backend="graph", **kw).total_tax
    try:
        solve_for_income(target, **kw, for_input=axis)
    except Exception as error:
        assert _typed(error), repr(error)


def test_unknown_state_output_is_unknown_output():
    """The review's witness: a state-prefixed invented name."""
    with pytest.raises(GraphInputError) as refused:
        solve_for_income(
            1,
            year=2025,
            state="CA",
            w2_income=50_000,
            eitc_eligible=False,
            output="state_not_a_real_output",
        )
    assert refused.value.code == "unknown_output"


def test_no_tax_state_effective_rate_is_refused_as_a_ratio():
    """An effective rate is a ratio, refused even where the state has no form."""
    with pytest.raises(GraphInputError) as refused:
        solve_for_income(
            1,
            year=2025,
            state="TX",
            w2_income=50_000,
            eitc_eligible=False,
            output="state_effective_tax_rate",
        )
    assert refused.value.code == "invalid_config"


def test_no_tax_state_total_is_a_typed_explained_outcome():
    """TX state tax is zero at every income: a target within tolerance of zero is met."""
    kw = {"year": 2025, "state": "TX", "w2_income": 50_000.0, "eitc_eligible": False}
    assert solve_for_income(0.0, **kw, output="state_total_tax") == 50_000.0
    assert solve_for_income(1e-7, **kw, output="state_total_tax") == 50_000.0
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(100.0, **kw, output="state_total_tax")
    assert raised.value.code == "no_bracket"


def test_va_joint_federal_only_goes_exact(routes):
    """Option D: joint ownership states no longer route to the float solver."""
    kw = {
        "year": 2025,
        "state": "VA",
        "filing_status": "Married/Joint",
        "eitc_eligible": False,
        "state_facts": state_facts.VA(spouse_virginia_adjusted_gross_income=0),
        "allow_unvalidated": True,
    }
    target = evaluate_return(backend="graph", **kw, w2_income=400_000).federal_total_tax
    solve_for_income(target, **kw, w2_income=250_000, output="federal_total_tax")
    assert routes == ["exact"]


MS_JOINT = {
    "year": 2025,
    "state": "MS",
    "filing_status": "Married/Joint",
    "eitc_eligible": False,
    "allow_unvalidated": True,
}


def test_ms_joint_consistent_facts_refusal_leads_with_the_reason_and_action():
    """Consistent facts: the message says what the solve did, not to fix the facts."""
    kw = MS_JOINT | {
        "w2_income": 80_000.0,
        "state_facts": state_facts.MS(
            taxpayer_adjusted_gross_income=50_000, spouse_adjusted_gross_income=30_000
        ),
    }
    evaluate_return(backend="graph", **kw)
    with pytest.raises(UnsupportedInputError) as refused:
        solve_for_income(9000.0, **kw, output="federal_total_tax")
    message = str(refused.value)
    assert refused.value.code == "invariant_failed"
    assert refused.value.identifier == "ms_agi_fact_consistency"
    assert message.startswith("The solve reached")
    assert "state=None" in message
    assert "ms_agi_fact_consistency" not in message
    assert "inconsistent" not in message


def test_ms_joint_inconsistent_seed_facts_are_reported_as_such():
    """Facts already wrong at the starting income: fix the facts comes first."""
    kw = MS_JOINT | {
        "w2_income": 50_000.0,
        "state_facts": state_facts.MS(
            taxpayer_adjusted_gross_income=1, spouse_adjusted_gross_income=0
        ),
    }
    with pytest.raises(UnsupportedInputError) as refused:
        solve_for_income(9000.0, **kw, output="federal_total_tax")
    assert refused.value.code == "invariant_failed"
    assert "Supply both" in str(refused.value)
    assert "state=None" not in str(refused.value)


def test_ms_joint_nearby_income_that_keeps_the_facts_consistent_solves():
    """A candidate the fixed facts still fit is returned (Astra's witness)."""
    kw = MS_JOINT | {
        "w2_income": 50_000.0,
        "state_facts": state_facts.MS(
            taxpayer_adjusted_gross_income=30_000, spouse_adjusted_gross_income=20_000
        ),
    }
    solved = solve_for_income(50_000.25, **kw, output="federal_adjusted_gross_income")
    public = evaluate_return(backend="graph", **(kw | {"w2_income": solved}))
    assert _within(public.federal_adjusted_gross_income, 50_000.25)


OWNER_FACTS = {
    "MS": state_facts.MS(
        taxpayer_adjusted_gross_income=50_000, spouse_adjusted_gross_income=30_000
    ),
    "VA": state_facts.VA(spouse_virginia_adjusted_gross_income=0),
}


@pytest.mark.parametrize(
    ("state", "operation", "phrase"),
    [
        ("MS", "solve", "state=None"),
        ("MS", "derivative", "Federal-only derivatives are supported"),
        ("VA", "solve", "Explicit federal-only outputs are supported"),
        ("VA", "derivative", "Explicit federal-only outputs are supported"),
    ],
)
def test_ownership_refusal_says_what_federal_only_does(state, operation, phrase):
    """The ownership text is accurate for each state and operation."""
    kw = MS_JOINT | {
        "state": state,
        "w2_income": 80_000.0,
        "state_facts": OWNER_FACTS[state],
    }
    with pytest.raises(UnsupportedInputError) as refused:
        if operation == "solve":
            solve_for_income(9000.0, **kw, output="total_tax")
        else:
            tenforty.marginal_rate(**kw, output="total_tax")
    assert refused.value.code == "planning_needs_owner"
    assert phrase in str(refused.value)

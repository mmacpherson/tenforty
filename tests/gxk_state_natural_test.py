"""Private exact natural preparation and replay for every in-scope state (gxk).

The private transport re-prepares a return from its original natural inputs on
every candidate and on the mandatory replay. Until this change it accepted only
federal and Mississippi rows. Each state's carriers now come from the verified
manifest: a bound fact's concept names the natural field it reads, and any
declared perturbation-ownership rule decides joint refusals. Nothing here is
hand-listed per state.

These are structural checks. A private natural point must equal the public
exact evaluation of the same return, and a degenerate bracket [w, w] at the
public value must be accepted and replayed. No tax amount is asserted.
"""

import struct
from fractions import Fraction

import pytest

from tenforty import evaluate_return, state_facts
from tenforty.errors import GraphInputError
from tenforty.graph_scope import graph_state_in_scope
from tenforty.mappings import STATE_FORM_NAMES
from tenforty.models import UnsupportedInputError

from .fixtures.helpers import native_graph_module

pytestmark = pytest.mark.requires_graph

YEARS = (2024, 2025)
STATUSES = ("Single", "Married/Joint", "Married/Sep", "Head_of_House", "Widow(er)")


def _states(year):
    return sorted(
        state.value for state in STATE_FORM_NAMES if graph_state_in_scope(state, year)
    )


@pytest.fixture
def qa(monkeypatch):
    """Run the adapter on the extension carrying the natural-solve transport."""
    from tenforty import _exact_federal_qa

    native = native_graph_module()
    monkeypatch.setattr(
        _exact_federal_qa, "_native", lambda: native._qa_natural_federal
    )
    return _exact_federal_qa.run


def _facts(state, status):
    if state == "PA" and status == "Married/Sep":
        return state_facts.PA(spouse_eligibility_income=0)
    if state == "MS" and status == "Married/Joint":
        return state_facts.MS(
            taxpayer_adjusted_gross_income=60_000, spouse_adjusted_gross_income=0
        )
    if state == "IN":
        return state_facts.IN(county_code=49)
    if state == "OH" and status == "Married/Joint":
        return state_facts.OH(spouses_both_have_qualifying_income=False)
    if state == "VA" and status == "Married/Joint":
        return state_facts.VA(spouse_virginia_adjusted_gross_income=0)
    return None


ROWS = [
    {"w2_income": 48_000.5},
    {
        "w2_income": 87_654.32,
        "taxable_interest": 1_234.56,
        "qualified_dividends": 1_111.11,
        "ordinary_dividends": 2_222.22,
        "self_employment_income": 5_000.5,
        "long_term_capital_gains": 9_876.54,
    },
]

CASES = [
    pytest.param(year, state, status, row, id=f"{year}-{state}-{status}-{index}")
    for year in YEARS
    for state in _states(year)
    for status in STATUSES
    for index, row in enumerate(ROWS)
]


def _point(qa, field, **kw):
    reply = qa(0.0, output=field, **kw)
    point = Fraction(int(reply["point"]["n"]), int(reply["point"]["d"]))
    return float(point)


def _owner_rule(year, state, status):
    """Return the form's declared perturbation-ownership rule for this status."""
    from tenforty.form_manifest import jurisdiction_form

    form = jurisdiction_form(year, state)
    return next(
        (
            rule["id"]
            for rule in (form or {}).get("planning", [])
            if status in rule["statuses"]
        ),
        None,
    )


def _kw(year, state, status, row):
    return {
        "year": year,
        "state": state,
        "filing_status": status,
        "eitc_eligible": False,
        "num_dependents": 1 if status == "Head_of_House" else 0,
        "state_facts": _facts(state, status),
        **row,
    }


def _public(kw):
    try:
        return evaluate_return(backend="graph", **kw)
    except ValueError:
        return None


@pytest.mark.parametrize(("year", "state", "status", "row"), CASES)
def test_state_natural_point_equals_public_exact_evaluation(
    qa, year, state, status, row
):
    """Private natural preparation reproduces the public exact return.

    A return the public path refuses is refused privately too.
    """
    kw = _kw(year, state, status, row)
    public = _public(kw)
    for field in ("federal_total_tax", "state_total_tax"):
        if public is None:
            with pytest.raises(ValueError):
                _point(qa, field, **kw)
            continue
        assert _point(qa, field, **kw) == getattr(public, field), field


@pytest.mark.parametrize(("year", "state", "status", "row"), CASES)
def test_state_degenerate_bracket_is_accepted_and_replayed(
    qa, year, state, status, row
):
    """A bracket [w, w] at the public state tax is accepted after a fresh replay.

    The ordinary output argument is used, so every state's public output
    mapping (a no-income-tax state's zero included) is exercised. A form that
    declares joint perturbation ownership refuses with planning_needs_owner.
    """
    kw = _kw(year, state, status, row)
    public = _public(kw)
    if public is None:
        return
    wages = row["w2_income"]

    def solve():
        return qa(
            public.state_total_tax,
            output="state_total_tax",
            for_input="w2_income",
            qa_bounds=(wages, wages),
            **kw,
        )

    rule = _owner_rule(year, state, status)
    if rule is not None:
        with pytest.raises(GraphInputError) as refused:
            solve()
        assert refused.value.code == "planning_needs_owner"
        assert refused.value.identifier == rule
        return
    reply = solve()
    assert reply["replays"] == 1
    assert reply["result"]["bits"] == struct.pack(">d", wages).hex()


def _output_node(year, state, field):
    from tenforty.backends.graph import (
        FEDERAL_OUTPUT_NODES,
        _state_output_node,
        state_output_lines,
    )
    from tenforty.models import OTSState

    if field.startswith("federal_"):
        return next(
            node for node, name in FEDERAL_OUTPUT_NODES.items() if name == field
        )
    line = state_output_lines(OTSState(state), year).get(field)
    if line is None:
        return None
    return _state_output_node(STATE_FORM_NAMES[OTSState(state)], line)


@pytest.mark.parametrize("year", YEARS)
def test_declared_ownership_rule_refuses_joint_state_solves(qa, year):
    """VA declares perturbation ownership for joint state outputs, so it refuses."""
    kw = {
        "year": year,
        "state": "VA",
        "filing_status": "Married/Joint",
        "eitc_eligible": False,
        "state_facts": _facts("VA", "Married/Joint"),
        "w2_income": 60_000.0,
    }
    node = _output_node(year, "VA", "state_total_tax")
    with pytest.raises(GraphInputError) as refused:
        qa(1.0, for_input="w2_income", qa_bounds=(0.0, 1e5), qa_outputs=(node,), **kw)
    assert refused.value.code == "planning_needs_owner"
    assert refused.value.identifier == "va_perturbation_ownership"


PA_SEPARATE = {
    "year": 2025,
    "state": "PA",
    "filing_status": "Married/Sep",
    "eitc_eligible": False,
}
PA_SPOUSE_FACT = "state_facts.PA.spouse_eligibility_income"


def test_conditional_required_fact_absent_is_refused(qa):
    """PA separate at $10,000 needs the spouse's income, as the public path says."""
    with pytest.raises(UnsupportedInputError):
        evaluate_return(backend="graph", **PA_SEPARATE, w2_income=10_000)
    with pytest.raises(GraphInputError) as refused:
        _point(qa, "state_total_tax", **PA_SEPARATE, w2_income=10_000)
    assert refused.value.code == "required_fact"
    assert refused.value.identifier == PA_SPOUSE_FACT


@pytest.mark.parametrize(
    "facts",
    [
        pytest.param(state_facts.PA(spouse_eligibility_income=0), id="explicit-zero"),
        pytest.param(state_facts.PA(separated_from_spouse=True), id="separated"),
    ],
)
def test_conditional_required_fact_satisfied_matches_public(qa, facts):
    """An explicit zero or a separated spouse satisfies the condition."""
    kw = {**PA_SEPARATE, "w2_income": 10_000, "state_facts": facts}
    public = evaluate_return(backend="graph", **kw)
    assert _point(qa, "state_total_tax", **kw) == public.state_total_tax


def test_conditional_required_fact_crossing_is_refused_at_the_candidate(qa):
    """From a valid row ($20,000), a candidate at $10,000 crosses into the condition.

    The requirement is checked on every prepared candidate and on the replay,
    not only on the starting row, so the solve refuses rather than return an
    income the public path would refuse.
    """
    kw = {**PA_SEPARATE, "w2_income": 20_000}
    evaluate_return(backend="graph", **kw)
    with pytest.raises(GraphInputError) as refused:
        qa(
            0.0,
            output="state_total_tax",
            for_input="w2_income",
            qa_bounds=(10_000.0, 10_000.0),
            **kw,
        )
    assert refused.value.code == "required_fact"
    assert refused.value.identifier == PA_SPOUSE_FACT


def test_other_jurisdictions_constants_are_not_outputs(qa):
    """A CA row cannot read another form's constant (Kentucky's standard deduction)."""
    with pytest.raises(GraphInputError) as refused:
        qa(
            0.0,
            qa_outputs=("ky_740_L10_std",),
            year=2025,
            state="CA",
            eitc_eligible=False,
            w2_income=50_000,
        )
    assert refused.value.code == "invalid_config"


def _captured_request(**kw):
    """Capture the adapter's native request for a row before it is sent."""
    import json

    from tenforty import _exact_federal_qa

    captured = {}

    def capture(graph, request):
        captured["graph"], captured["request"] = graph, json.loads(request)
        return json.dumps({"point": {"n": "0", "d": "1"}, "work": 0})

    original = _exact_federal_qa._native
    _exact_federal_qa._native = lambda: capture
    try:
        _exact_federal_qa.run(0.0, **kw)
    finally:
        _exact_federal_qa._native = original
    return captured["graph"], captured["request"]


def _native_point(graph, request):
    import json

    return json.loads(
        native_graph_module()._qa_natural_federal(graph, json.dumps(request))
    )


@pytest.mark.parametrize(
    ("output", "accepted"),
    [
        pytest.param("tx_notax_L1_tx_tax", True, id="own-no-tax-line"),
        pytest.param("ky_740_L10_std", False, id="foreign-nonzero-constant"),
        pytest.param("ak_notax_L1_ak_tax", False, id="foreign-zero"),
        pytest.param("ca_540_L64_ca_total_tax", False, id="input-reading"),
    ],
)
def test_formless_output_ownership_is_authenticated_natively(output, accepted):
    """Rust decides a formless row's own outputs from the verified manifest.

    The request is edited after the adapter builds it, so the native boundary
    itself must refuse outputs the selected no-tax jurisdiction does not own.
    """
    graph, request = _captured_request(
        year=2025, state="TX", eitc_eligible=False, w2_income=50_000
    )
    request["outputs"] = [output]
    # An allowlist carried in the request would be the caller's word, not
    # proof; edit any such field too, as a forged request would.
    if "state_outputs" in request:
        request["state_outputs"] = [output]
    if accepted:
        reply = _native_point(graph, request)
        assert reply["point"] == {"n": "0", "d": "1"}
    else:
        with pytest.raises(GraphInputError) as refused:
            _native_point(graph, request)
        assert refused.value.code == "invalid_config"


def test_formless_override_is_refused_on_a_row_with_a_form():
    """A CA row (which has a manifest form) cannot claim a no-tax jurisdiction."""
    graph, request = _captured_request(
        year=2025, state="CA", eitc_eligible=False, w2_income=50_000
    )
    request["formless"] = "KY"
    request["outputs"] = ["ky_740_L10_std"]
    with pytest.raises(GraphInputError) as refused:
        _native_point(graph, request)
    assert refused.value.code == "invalid_config"


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("jurisdiction", "output"),
    [
        pytest.param("KY", "ky_740_L10_std", id="KY"),
        pytest.param("DC", "dc_d40_L5_dc_standard_deduction", id="DC"),
    ],
)
def test_undeclared_income_tax_jurisdiction_is_not_formless(year, jurisdiction, output):
    """An out-of-scope income-tax form cannot pass as a no-tax jurisdiction.

    Kentucky and DC levy income tax; their forms are only undeclared in the
    manifest. Eligibility must come from a positive no-income-tax declaration.
    """
    graph, request = _captured_request(
        year=year, state="TX", eitc_eligible=False, w2_income=50_000
    )
    request["formless"] = jurisdiction
    request["outputs"] = [output]
    with pytest.raises(GraphInputError) as refused:
        _native_point(graph, request)
    assert refused.value.code == "invalid_config"


def test_transport_caps_admit_64_routes_and_refuse_65():
    """The federal routes outgrew the old 32 cap; 64 is accepted and 65 refused.

    Empty extra routes carry no input, so only the count changes.
    """
    import json

    graph, request = _captured_request(
        year=2025, state="CA", eitc_eligible=False, w2_income=50_000
    )
    assert 32 < len(request["routes"]) <= 64

    def padded(field, count):
        edited = json.loads(json.dumps(request))
        index = 0
        while len(edited[field]) < count:
            if field == "routes":
                edited["routes"][f"pad_{index}"] = []
            else:
                edited["raw"].append(edited["raw"][0])
            index += 1
        return edited

    assert (
        _native_point(graph, padded("routes", 64))["point"]
        == _native_point(graph, request)["point"]
    )
    for field in ("routes", "raw"):
        with pytest.raises(GraphInputError) as refused:
            _native_point(graph, padded(field, 65))
        assert refused.value.code == "invalid_config"

"""Every public way to compute a return applies the 2025.14 refusals.

Graph: a state outside graph scope is refused unless ``allow_unvalidated=True``,
which must be a real bool. OTS: every tax year from 2024 is refused, being
graph-only; in the tests' OTS reference, every Michigan return, and a nonzero
state input the OTS map does not deliver, are refused. Entry points are
enumerated from the
package and the backend classes, so a new public method fails here until it is
listed with its witness.
"""

import inspect

import pytest

import tenforty
from tenforty import UnsupportedInputError, UnsupportedReturnError, core
from tenforty.backends import get_backend
from tenforty.backends.graph import GraphBackend
from tenforty.backends.ots import OTSBackend
from tenforty.models import OTSState, TaxReturnInput

from .fixtures import ots_reference
from .fixtures.helpers import out_of_scope_ots_state

UNVALIDATED_STATE, UNVALIDATED_REASON = out_of_scope_ots_state(2025)

# Every OTS-served 2024-2025 state is in graph scope, so the out-of-scope OTS
# witness is held out by a fixture (tests/fixtures/helpers.py).
pytestmark = pytest.mark.usefixtures("held_out_ots_witness")
UNVALIDATED_WITNESS = {
    "year": 2025,
    "state": UNVALIDATED_STATE,
    "filing_status": "Married/Joint",
    "w2_income": 100_000.0,
    "num_dependents": 2,
}
FEDERAL = "federal_total_tax"


def _own_federal_tax() -> float:
    return tenforty.evaluate_return(
        **UNVALIDATED_WITNESS, backend="graph", allow_unvalidated=True
    ).federal_total_tax


def _graph_backends():
    return [GraphBackend(), get_backend("graph", year=2025)]


def _batch(backend, **kw):
    return backend.evaluate_batch(
        2025,
        OTSState(UNVALIDATED_STATE),
        {"w2_income": [100_000.0], "num_dependents": [2.0]},
        ["Married/Joint"],
        mode="zip",
        **kw,
    )


GRAPH_ENTRY_POINTS = {
    "evaluate_return": lambda **kw: tenforty.evaluate_return(
        **UNVALIDATED_WITNESS, backend="graph", **kw
    ),
    "evaluate_returns": lambda **kw: tenforty.evaluate_returns(
        **UNVALIDATED_WITNESS, backend="graph", **kw
    ),
    "marginal_rate": lambda **kw: tenforty.marginal_rate(
        **UNVALIDATED_WITNESS, output=FEDERAL, **kw
    ),
    "marginal_rates": lambda **kw: tenforty.marginal_rates(
        **UNVALIDATED_WITNESS, output=FEDERAL, **kw
    ),
    "solve_for_income": lambda **kw: tenforty.solve_for_income(
        target_tax=_own_federal_tax(),
        **UNVALIDATED_WITNESS,
        output=FEDERAL,
        **kw,
    ),
    "get_backend": lambda **kw: get_backend(
        "graph", year=2025, state=UNVALIDATED_STATE, **kw
    ),
}
for index, backend in enumerate(_graph_backends()):
    where = "GraphBackend()" if index == 0 else "get_backend('graph')"
    GRAPH_ENTRY_POINTS |= {
        f"{where}.evaluate": lambda backend=backend, **kw: backend.evaluate(
            TaxReturnInput(**UNVALIDATED_WITNESS), **kw
        ),
        f"{where}.evaluate_batch": lambda backend=backend, **kw: _batch(backend, **kw),
        f"{where}.gradient": lambda backend=backend, **kw: backend.gradient(
            TaxReturnInput(**UNVALIDATED_WITNESS), FEDERAL, "w2_income", **kw
        ),
        f"{where}.gradients": lambda backend=backend, **kw: backend.gradients(
            TaxReturnInput(**UNVALIDATED_WITNESS), FEDERAL, **kw
        ),
        f"{where}.solve": lambda backend=backend, **kw: backend.solve(
            TaxReturnInput(**UNVALIDATED_WITNESS),
            FEDERAL,
            _own_federal_tax(),
            "w2_income",
            **kw,
        ),
    }

PUBLIC_GRAPH_METHODS = {"evaluate", "evaluate_batch", "gradient", "gradients", "solve"}
PUBLIC_FUNCTIONS = {
    "evaluate_return",
    "evaluate_returns",
    "marginal_rate",
    "marginal_rates",
    "solve_for_income",
}


def test_the_enumeration_covers_every_public_graph_method():
    """A new public GraphBackend method must join GRAPH_ENTRY_POINTS."""
    public = {
        name
        for name, member in inspect.getmembers(GraphBackend, inspect.isfunction)
        if not name.startswith("_") and name != "is_available"
    }
    assert public == PUBLIC_GRAPH_METHODS
    for method in PUBLIC_GRAPH_METHODS:
        assert f"GraphBackend().{method}" in GRAPH_ENTRY_POINTS
        assert f"get_backend('graph').{method}" in GRAPH_ENTRY_POINTS


def test_the_enumeration_covers_every_public_function():
    """A new top-level computing function must join GRAPH_ENTRY_POINTS."""
    exported = {
        name
        for name in dir(tenforty)
        if not name.startswith("_")
        and inspect.isfunction(getattr(tenforty, name))
        and getattr(tenforty, name).__module__ == "tenforty.core"
    }
    assert exported == PUBLIC_FUNCTIONS
    assert PUBLIC_FUNCTIONS <= set(GRAPH_ENTRY_POINTS)


@pytest.mark.requires_graph
@pytest.mark.parametrize("name", sorted(GRAPH_ENTRY_POINTS))
def test_graph_entry_point_refuses_an_unvalidated_state(name):
    """The unvalidated witness is refused, naming its reason, without the opt-in."""
    with pytest.raises(UnsupportedReturnError, match="not yet validated"):
        GRAPH_ENTRY_POINTS[name]()


@pytest.mark.requires_graph
@pytest.mark.parametrize("name", sorted(GRAPH_ENTRY_POINTS))
def test_graph_entry_point_computes_with_the_opt_in(name):
    """With allow_unvalidated=True the same call computes."""
    assert GRAPH_ENTRY_POINTS[name](allow_unvalidated=True) is not None


@pytest.mark.requires_graph
@pytest.mark.parametrize("value", ["False", "True", 1, 0, None])
@pytest.mark.parametrize("name", sorted(GRAPH_ENTRY_POINTS))
def test_graph_entry_point_requires_a_real_bool(name, value):
    """A string, number or None is not an acknowledgment, even "True"."""
    with pytest.raises(TypeError, match="allow_unvalidated must be True or False"):
        GRAPH_ENTRY_POINTS[name](allow_unvalidated=value)


OTS_ENTRY_POINTS = {
    "evaluate_return": lambda **kw: tenforty.evaluate_return(backend="ots", **kw),
    "evaluate_returns": lambda **kw: tenforty.evaluate_returns(backend="ots", **kw),
    "OTSBackend().evaluate": lambda **kw: OTSBackend().evaluate(TaxReturnInput(**kw)),
    "get_backend('ots').evaluate": lambda **kw: get_backend(
        "ots", year=kw["year"]
    ).evaluate(TaxReturnInput(**kw)),
    "core.evaluate_natural_input_form": lambda **kw: core.evaluate_natural_input_form(
        TaxReturnInput(**kw).year,
        TaxReturnInput(**kw).state,
        TaxReturnInput(**kw).model_dump(exclude={"year", "state"}),
    ),
}


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("name", sorted(OTS_ENTRY_POINTS))
def test_ots_entry_point_refuses_a_graph_only_year(name, year):
    """No public OTS path computes a tax year from 2024: the graph is its engine."""
    with pytest.raises(UnsupportedReturnError) as refusal:
        OTS_ENTRY_POINTS[name](year=year, state="MA", w2_income=60_000.0)
    assert refusal.value.code == "graph_only_year"
    assert refusal.value.details == {"tax_year": year}


@pytest.mark.requires_ots
@pytest.mark.parametrize("name", sorted(OTS_ENTRY_POINTS))
def test_ots_entry_point_refuses_michigan(name):
    """No OTS path computes a Michigan return, in the tests' OTS reference."""
    with (
        ots_reference.reference(),
        pytest.raises(UnsupportedReturnError, match="OTS Michigan applies no"),
    ):
        OTS_ENTRY_POINTS[name](year=2025, state="MI", w2_income=85_000.0)


@pytest.mark.requires_ots
@pytest.mark.parametrize("name", sorted(OTS_ENTRY_POINTS))
def test_ots_entry_point_refuses_an_undelivered_state_input(name):
    """No public OTS path drops MA long-term gains silently.

    MA 2023 is OTS-only, so auto reaches the same OTS refusal.
    """
    with pytest.raises(UnsupportedInputError, match="long_term_capital_gains"):
        OTS_ENTRY_POINTS[name](
            year=2023, state="MA", w2_income=60_000.0, long_term_capital_gains=1.0
        )


@pytest.mark.requires_graph
def test_the_default_is_not_an_ots_entry_point_for_graph_years():
    """An omitted backend is "auto": Michigan, which OTS refuses, computes on graph."""
    call = {"year": 2025, "state": "MI", "w2_income": 85_000.0}
    assert tenforty.evaluate_return(**call) == tenforty.evaluate_return(
        **call, backend="graph"
    )


@pytest.mark.requires_ots
def test_the_default_reaches_the_ots_refusals_where_it_routes_to_ots():
    """Before 2024 the default routes to OTS and meets its input refusals."""
    with pytest.raises(UnsupportedInputError, match="long_term_capital_gains"):
        tenforty.evaluate_return(
            year=2023, state="MA", w2_income=60_000.0, long_term_capital_gains=1.0
        )


@pytest.mark.requires_ots
@pytest.mark.parametrize("name", sorted(OTS_ENTRY_POINTS))
@pytest.mark.requires_ots_reference
def test_ots_entry_point_still_computes_a_served_return(name):
    """The refusals are narrow: an ordinary MA return computes everywhere."""
    assert OTS_ENTRY_POINTS[name](year=2023, state="MA", w2_income=60_000.0) is not None
    with ots_reference.reference():
        result = OTS_ENTRY_POINTS[name](year=2025, state="MA", w2_income=60_000.0)
    assert result is not None


# --- Required facts: the opt-in lifts scope, never a required fact ----------

REQUIRED_FACT_CASES = [
    pytest.param(
        "OH", "Married/Joint", "spouses_both_have_qualifying_income", id="OH-MFJ"
    ),
    pytest.param("MS", "Married/Joint", "taxpayer_adjusted_gross_income", id="MS-MFJ"),
    pytest.param("MS", "Widow(er)", "head_of_family_eligible", id="MS-QSS"),
    pytest.param("MO", "Single", "eitc_eligible", id="MO-EIC"),
]


def _fact_entry_points(state, status):
    tax_return = {
        "year": 2025,
        "state": state,
        "filing_status": status,
        "w2_income": 60_000.0,
    }
    tax_input = TaxReturnInput(**tax_return)
    batch_args = (
        2025,
        OTSState(state),
        {"w2_income": [60_000.0]},
        [status],
    )
    entries = {
        "evaluate_return": lambda **kw: tenforty.evaluate_return(
            **tax_return, backend="graph", **kw
        ),
        "evaluate_returns": lambda **kw: tenforty.evaluate_returns(
            **tax_return, backend="graph", **kw
        ),
        "marginal_rate": lambda **kw: tenforty.marginal_rate(
            **tax_return, output=FEDERAL, **kw
        ),
        "marginal_rates": lambda **kw: tenforty.marginal_rates(
            **tax_return, output=FEDERAL, **kw
        ),
        "solve_for_income": lambda **kw: tenforty.solve_for_income(
            target_tax=5_000.0, **tax_return, output=FEDERAL, **kw
        ),
    }
    for where, backend in (
        ("GraphBackend()", GraphBackend()),
        ("get_backend('graph')", get_backend("graph", year=2025)),
    ):
        entries |= {
            f"{where}.evaluate": lambda b=backend, **kw: b.evaluate(tax_input, **kw),
            f"{where}.evaluate_batch": lambda b=backend, **kw: b.evaluate_batch(
                *batch_args, mode="zip", **kw
            ),
            f"{where}.gradient": lambda b=backend, **kw: b.gradient(
                tax_input, FEDERAL, "w2_income", **kw
            ),
            f"{where}.gradients": lambda b=backend, **kw: b.gradients(
                tax_input, FEDERAL, **kw
            ),
            f"{where}.solve": lambda b=backend, **kw: b.solve(
                tax_input, FEDERAL, 5_000.0, "w2_income", **kw
            ),
        }
    return entries


FACT_ENTRY_NAMES = sorted(_fact_entry_points("OH", "Married/Joint"))


def test_required_fact_entry_points_cover_every_graph_entry_point():
    """The required-fact matrix uses the same entry points as the scope matrix."""
    assert set(FACT_ENTRY_NAMES) == set(GRAPH_ENTRY_POINTS) - {"get_backend"}


@pytest.mark.requires_graph
@pytest.mark.parametrize("name", FACT_ENTRY_NAMES)
@pytest.mark.parametrize(("state", "status", "fact"), REQUIRED_FACT_CASES)
def test_the_opt_in_never_supplies_a_required_fact(name, state, status, fact):
    """With allow_unvalidated=True a missing required fact still refuses."""
    entry = _fact_entry_points(state, status)[name]
    with pytest.raises(UnsupportedInputError, match=fact):
        entry(allow_unvalidated=True)


@pytest.mark.requires_graph
@pytest.mark.parametrize("name", FACT_ENTRY_NAMES)
@pytest.mark.parametrize(("state", "status", "fact"), REQUIRED_FACT_CASES)
def test_a_missing_required_fact_refuses_without_the_opt_in(name, state, status, fact):
    """Without the opt-in the return is refused too: by scope, or by the fact."""
    entry = _fact_entry_points(state, status)[name]
    with pytest.raises(UnsupportedReturnError):
        entry()

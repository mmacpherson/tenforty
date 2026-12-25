# ruff: noqa: D100, D103
import re

from tenforty.core import map_natural_to_ots_input
from tenforty.graph_scope import exclusion_reasons, graph_state_in_scope
from tenforty.models import (
    STATE_TO_FORM,
    OTSFilingStatus,
    OTSState,
)
from tenforty.routing import graph_covers

from .ots_reference import REFERENCE_OTS

NATURAL_FORM_CONFIG = REFERENCE_OTS.natural
"""tenforty's OTS maps for every year the tests run OTS, the reference years included."""
OTS_REFUSED_RETURNS = REFERENCE_OTS.refused_returns


def ots_covers(year: int, state: OTSState | None) -> bool:
    """Whether the tests' OTS (shipped and reference years) maps this return."""
    if year not in REFERENCE_OTS.years:
        return False
    state_form = STATE_TO_FORM.get(state) if state is not None else None
    return state_form is None or (year, state_form) in NATURAL_FORM_CONFIG


_OTS_CRASH_FORMS = {"PA_40"}


def graph_backend_available() -> bool:
    try:
        import tenforty.graphlib  # noqa: F401

        return True
    except ImportError:
        return False


def _ots_accepts_filing_status(
    year: int, form_id: str, filing_status: OTSFilingStatus | str
) -> bool:
    input_map = NATURAL_FORM_CONFIG[(year, form_id)].input_map
    try:
        map_natural_to_ots_input(
            {"filing_status": OTSFilingStatus(filing_status)}, input_map
        )
    except ValueError:
        return False
    return True


def is_state_supported(
    year: int,
    state: OTSState | str | None,
    filing_status: OTSFilingStatus | str | None = None,
) -> bool:
    if state is None:
        return True
    state_enum = state if isinstance(state, OTSState) else OTSState(state)
    form_id = STATE_TO_FORM.get(state_enum)
    if form_id is None:
        return True
    if form_id in _OTS_CRASH_FORMS:
        return False
    if (year, form_id) not in NATURAL_FORM_CONFIG:
        return False
    if (state_enum, year) in OTS_REFUSED_RETURNS:
        return False
    return filing_status is None or _ots_accepts_filing_status(
        year, form_id, filing_status
    )


FEDERAL_TAX_TABLE_CEILING = 100_000.0


def federal_tax_table_applies(cases) -> bool:
    """Whether any return prices Form 1040 line 16 from the IRS Tax Table.

    The Qualified Dividends and Capital Gain Tax Worksheet line 5 is at most
    line 15 (and equals it without preferential income), so the table prices a
    line-16 amount exactly when line 5 is under $100,000. There the reported tax
    is a staircase whose planning slope is the rate at the row midpoint, so a
    finite difference of the reported value is no derivative oracle; the
    planning twin (tests/fixtures/planning_twin.py) supplies one.
    """
    from tenforty.backends.graph import GraphBackend
    from tenforty.models import TaxReturnInput

    backend = GraphBackend()
    return any(
        backend._create_evaluator(TaxReturnInput(**case))[0].eval("us_1040_qcgws_5")
        < FEDERAL_TAX_TABLE_CEILING
        for case in cases
    )


HELD_OUT_REASON = "policy: test witness held out of graph scope"
"""The reason the ``held_out_ots_witness`` fixture gives its held-out state."""


def _ots_served_graph_states(year: int) -> list[OTSState]:
    return [
        state
        for state in sorted(
            (member for member in OTSState if member is not OTSState.NONE),
            key=lambda member: member.value,
        )
        if STATE_TO_FORM.get(state) is not None
        and ots_covers(year, state)
        and is_state_supported(year, state)
        and graph_covers(year, state)
    ]


def out_of_scope_ots_state(year: int) -> tuple[str, str]:
    """Return an OTS-served state graph keeps out of auto scope, and its regex.

    The witness is the first such state in sorted order, so admitting states to
    graph scope moves it rather than breaking the tests that use it. The regex
    matches the first of its exclusion reasons. Once every OTS-served state is
    in scope, the witness is the first OTS-served state, held out of scope by
    the ``held_out_ots_witness`` fixture with ``HELD_OUT_REASON``; a test that
    uses this witness needs that fixture.
    """
    served = _ots_served_graph_states(year)
    for state in served:
        if not graph_state_in_scope(state, year):
            return state.value, re.escape(exclusion_reasons(state, year)[0])
    if not served:
        raise LookupError(f"no OTS-served {year} state has a graph form")
    return served[0].value, re.escape(HELD_OUT_REASON)


def hold_out_ots_witness(monkeypatch, years=(2024, 2025)) -> None:
    """Hold each year's ``out_of_scope_ots_state`` witness out of graph scope.

    Routing reads ``graph_scope.IN_SCOPE`` and ``POLICY_EXCLUSIONS`` on each
    call, so removing the witness from one and naming it in the other gives an
    OTS-served state that ``auto`` and ``backend="graph"`` refuse, exactly as
    for a state held out by a real decision. Nothing
    changes when a real out-of-scope state exists.
    """
    from tenforty import graph_scope

    in_scope = set(graph_scope.IN_SCOPE)
    exclusions = dict(graph_scope.POLICY_EXCLUSIONS)
    for year in years:
        state = OTSState(out_of_scope_ots_state(year)[0])
        if (state, year) in in_scope:
            in_scope.discard((state, year))
            exclusions[(state, year)] = HELD_OUT_REASON
    monkeypatch.setattr(graph_scope, "IN_SCOPE", frozenset(in_scope))
    monkeypatch.setattr(graph_scope, "POLICY_EXCLUSIONS", exclusions)


def native_graph_module():
    """Return the installed graph extension, or the one TENFORTY_GXK_QA_LIBRARY names.

    The private exact runtime and its hooks ship in the default extension; the
    environment variable still lets a reviewer point the suite at another build.
    """
    import importlib.util
    import os
    from pathlib import Path

    library = os.environ.get("TENFORTY_GXK_QA_LIBRARY")
    if library is None:
        from tenforty.graphlib import graphlib as native

        return native
    spec = importlib.util.spec_from_file_location("graphlib", Path(library))
    native = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(native)
    return native

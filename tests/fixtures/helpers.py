# ruff: noqa: D100, D103
import re

from tenforty.core import map_natural_to_ots_input
from tenforty.graph_scope import exclusion_reasons, graph_state_in_scope
from tenforty.models import (
    NATURAL_FORM_CONFIG,
    STATE_TO_FORM,
    OTSFilingStatus,
    OTSState,
)
from tenforty.routing import OTS_REFUSED_RETURNS, graph_covers, ots_covers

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


def out_of_scope_ots_state(year: int) -> tuple[str, str]:
    """Return an OTS-served state graph keeps out of auto scope, and its regex.

    The witness is the first such state in sorted order, so admitting states to
    graph scope moves it rather than breaking the tests that use it. The regex
    matches the first of its exclusion reasons.
    """
    states = sorted(
        (member for member in OTSState if member is not OTSState.NONE),
        key=lambda member: member.value,
    )
    for state in states:
        if (
            STATE_TO_FORM.get(state) is not None
            and ots_covers(year, state)
            and is_state_supported(year, state)
            and graph_covers(year, state)
            and not graph_state_in_scope(state, year)
        ):
            return state.value, re.escape(exclusion_reasons(state, year)[0])
    raise LookupError(
        f"every OTS-served {year} state is in graph scope; these tests need a "
        "new out-of-scope witness"
    )

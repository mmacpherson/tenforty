"""Bind 2026 state estimates to compiler declarations."""

from dataclasses import replace

from tenforty import routing, state_facts
from tenforty.graph_scope import NO_INCOME_TAX_STATES
from tenforty.mappings import STATE_FORM_NAMES, state_output_lines


def _zero_routes(loaded):
    """Admit only independently covered states with one matching compiler declaration."""
    if loaded.year != 2026:
        return {}
    routes = {}
    inventory = loaded.manifest["inventory"]
    for state in NO_INCOME_TAX_STATES:
        form = STATE_FORM_NAMES[state]
        entries = [r for r in inventory if r["form"] == form]
        if len(entries) != 1:
            continue
        declarations = entries[0].get("no_individual_income_tax", [])
        line = state_output_lines(state, loaded.year).get("state_total_tax")
        if (
            line
            and len(declarations) == 1
            and declarations[0].get("statement")
            and declarations[0].get("node") == f"{form}_{line}"
        ):
            routes[state.value] = declarations[0]
    return routes


def with_state(loaded, values, prepared):
    """Attach the declared output and the same state disclosures as released returns."""
    state = routing._state_value(values["state"])
    if state is None:
        return prepared
    declaration = _zero_routes(loaded).get(state.value)
    if not declaration:
        raise RuntimeError(f"Missing state declaration for {loaded.year}/{state.value}")
    row = state_facts.fact_row(loaded.year, state, values["filing_status"], "graph")
    records = state_facts.recorded_assumptions(
        row,
        {},
        inputs={"long_term_capital_gains": float(values["long_term_capital_gains"])},
    )
    return replace(
        prepared,
        state_tax_node=declaration["node"],
        state_records=tuple(r for r in records if r.state == state.value),
    )

"""Private, wage-only prepared MS point; no public graph dispatch changes."""

from __future__ import annotations

import json

from . import state_facts as facts
from ._exact_federal_qa import _AMOUNTS, _bits
from .backends.graph import (
    _forms_dir,
    _require_supported_inputs_before_invariants,
    _validate_declared_bound_facts,
)
from .core import _check_routed_facts
from .form_manifest import verify_graph_artifact
from .mappings import FILING_STATUS_MAP
from .models import OTSState, TaxReturnInput

_PREPARED_MS_YEARS: tuple[int, ...] = (2024, 2025)


def _native():
    from .graphlib import _graphlib

    return _graphlib._qa_ms_prepared


def _prepare(model, state_facts, outputs, work):
    """Validate the supported private shape and select complete MS rule inventory."""
    if not isinstance(model, TaxReturnInput) or model.state != OTSState.MS:
        raise ValueError("Private prepared point requires an MS model")
    year = model.year.value
    if year not in _PREPARED_MS_YEARS:
        raise ValueError("Private prepared point requires a shipped MS year")
    graph, manifest = verify_graph_artifact(_forms_dir(), year)
    form = next(
        (form for form in manifest["forms"] if form["jurisdiction"] == "MS"), None
    )
    if form is None or not form["invariants"]:
        raise ValueError("Verified MS invariant inventory is missing")
    if state_facts is not None and not isinstance(state_facts, facts.MS):
        raise ValueError("Private prepared point requires MS state facts")
    models = facts.normalize(state_facts)
    fact_row = facts.fact_row(model.year, model.state, model.filing_status, "graph")
    facts.check_projection(models, [fact_row])
    _check_routed_facts(models, [fact_row])
    supplied = facts.active_facts(state_facts, fact_row)
    row = model.model_copy(deep=True)
    row._state_facts = supplied
    _require_supported_inputs_before_invariants((row,))
    if any(getattr(row, field) for field in _AMOUNTS - {"w2_income"}):
        raise ValueError("Private prepared point supports wage-only rows")
    if row.federal_itemized is not None or row.qbi_is_sstb:
        raise ValueError(
            "Private prepared point does not prepare itemized or QBI facts"
        )
    if row.filer_65_or_older or row.spouse_65_or_older or row.dependent_exemptions:
        raise ValueError("Private prepared point does not prepare extra exemptions")
    if (
        not isinstance(outputs, tuple)
        or len(outputs) != 1
        or outputs[0] not in {"ms_80105_L17_ms_computed_tax", "us_1040_L1a_wages"}
    ):
        raise ValueError("Unsupported private prepared output")
    if type(work) is not int or not 0 <= work < 1 << 64:
        raise ValueError("Invalid private prepared work allowance")
    _validate_declared_bound_facts(row, form)
    values = {
        "ms_80105_L38_wages": row.w2_income,
        "us_1040_L1a_wages": row.w2_income,
        "ms_80105_Dependents": row.num_dependents,
    }
    for fact in form["facts"]:
        if fact["kind"] == "state" and supplied.get(fact["field"]) is not None:
            values[fact["node"]] = supplied[fact["field"]]
    payload = {
        "year": year,
        "status": FILING_STATUS_MAP[row.filing_status],
        "inputs": [(name, _bits(float(value))) for name, value in values.items()],
        "require": [rule["id"] for rule in form["invariants"]],
        "outputs": list(outputs),
        "work": work,
    }
    return graph, payload


def run(
    model,
    *,
    state_facts=None,
    qa_outputs=("ms_80105_L17_ms_computed_tax",),
    qa_work=1 << 32,
):
    """Run MS whole-context preflight then a feature-gated exact prepared point."""
    graph, payload = _prepare(model, state_facts, qa_outputs, qa_work)
    return json.loads(_native()(graph, json.dumps(payload, separators=(",", ":"))))

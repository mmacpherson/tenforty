"""Private transport to the exact natural solver.

`run` is the QA adapter over raw solve_for_income arguments; `solve_row` is the
exact public solve's engine over a validated return.
"""

from __future__ import annotations

import inspect
import json
import math
import struct
from fractions import Fraction

from pydantic import ConfigDict, TypeAdapter

from .backends.graph import (
    FEDERAL_OUTPUT_NODES,
    STATE_FORM_NAMES,
    _forms_dir,
    _require_supported_inputs_before_invariants,
    _state_output_node,
    _validate_declared_bound_facts,
    state_output_lines,
)
from .core import _graph_facts, solve_for_income
from .form_manifest import concept_fields, verify_graph_artifact
from .mappings import FILING_STATUS_MAP, NATURAL_TO_NODES, federal_nodes_for
from .models import DEDUCTION_CHOICE_ENCODING, FederalItemized, OTSState, TaxReturnInput

_SIGNATURE = inspect.signature(solve_for_income)
_MODEL_FIELDS = TaxReturnInput.model_fields
_ORDINARY = TypeAdapter(
    _MODEL_FIELDS["ordinary_dividends"].rebuild_annotation(),
    config=ConfigDict(allow_inf_nan=False),
)
_NATURAL_SOLVE_YEARS: tuple[int, ...] = (2024, 2025)
_FLOAT = TypeAdapter(float, config=ConfigDict(allow_inf_nan=False))
_DERIVED = frozenset(
    {
        "schedule_8812_qualifying_children",
        "schedule_8812_other_dependents",
        "schedule_eic_qualifying_children",
        "schedule_eic_eligible",
        "schedule_se_ss_wages",
        "schedule_se_filer_profit",
        "itemized_amt_difference",
    }
)
_FIXED = frozenset(
    {
        "standard_or_itemized",
        "filer_65_or_older",
        "spouse_65_or_older",
        "filer_blind",
        "spouse_blind",
        "filer_claimable_as_dependent",
        "spouse_claimable_as_dependent",
        "apart_last_six_months",
        "separation_agreement_or_decree",
        "separate_homes_at_year_end",
        "lived_with_spouse",
        "qbi_is_sstb",
    }
)
_AMOUNTS = frozenset(NATURAL_TO_NODES) - _DERIVED - _FIXED
_OUTPUTS = {value: key for key, value in FEDERAL_OUTPUT_NODES.items()}


def _native():
    from .graphlib import _graphlib

    return _graphlib._qa_natural_federal


def _bits(amount: float) -> dict[str, str]:
    if not math.isfinite(amount):
        raise ValueError("Private natural solve requires a finite amount")
    return {"bits": struct.pack(">d", amount).hex()}


def _ratio(value: Fraction) -> dict[str, str]:
    return {"n": str(value.numerator), "d": str(value.denominator)}


def _bound_scalar(value) -> None:
    if (isinstance(value, (str, bytes)) and len(value) > 128) or (
        isinstance(value, int) and value.bit_length() > 1024
    ):
        raise ValueError("Private federal input exceeds its transport limit")


def _copy_fields(values: dict) -> dict:
    """Copy only the accepted structural and nested shapes."""
    copy = values.copy()
    for name, value in copy.items():
        if name == "federal_itemized" and isinstance(value, FederalItemized):
            copy[name] = {
                "regular_tax": value.regular_tax,
                "amt": value.amt,
            }
        elif isinstance(value, dict):
            if name != "federal_itemized" or len(value) > 2:
                raise ValueError("Unsupported private federal input shape")
            if any(not isinstance(key, str) or len(key) > 32 for key in value):
                raise ValueError("Unsupported private federal itemized field")
            for scalar in value.values():
                _bound_scalar(scalar)
            copy[name] = value.copy()
        else:
            _bound_scalar(value)
    return copy


def _row(model: TaxReturnInput, supplied: set[str]) -> tuple[str, dict, dict]:
    """Authenticate the graph and describe a validated row's fixed context.

    Returns the graph text, the request fields that do not depend on the
    question asked, and the outputs the row can name by public field.
    """
    year = model.year.value
    graph, manifest = verify_graph_artifact(_forms_dir(), year)
    # No federal form obligations can be skipped if one is added later.
    if any(form["form"].startswith("us_") for form in manifest["forms"]):
        raise ValueError("Private federal declaration preflight is unavailable")
    state = None
    require = []
    available_outputs = {field: (node,) for field, node in _OUTPUTS.items()}
    available_outputs["total_tax"] = (_OUTPUTS["federal_total_tax"],)
    form = next(
        (
            item
            for item in manifest["forms"]
            if model.state != OTSState.NONE
            and item["jurisdiction"] == model.state.value
        ),
        None,
    )
    if form is not None:
        _validate_declared_bound_facts(model, form)
        require = [rule["id"] for rule in form["invariants"]]
        concepts = concept_fields(year)
        status = model.filing_status.value
        # A bound fact whose natural has no federal route (a count, or a
        # state-only amount) carries the row's value; the rest are copied
        # from the prepared federal values in Rust.
        unrouted = sorted(
            {
                concepts[fact["concept"]][0]
                for fact in form["facts"]
                if fact["kind"] == "bound"
                and any(policy["status"] == status for policy in fact["policies"])
                and concepts[fact["concept"]][0] not in NATURAL_TO_NODES
            }
        )
        state = {
            "jurisdiction": model.state.value,
            "supplied": sorted(supplied),
            "facts": [
                [fact["node"], _bits(float(model._state_facts[fact["field"]]))]
                for fact in form["facts"]
                if fact["kind"] == "state"
                and model._state_facts.get(fact["field"]) is not None
            ],
            "naturals": [
                [field, _bits(float(getattr(model, field) or 0))] for field in unrouted
            ],
        }
        for output in form["outputs"]:
            available_outputs[output["field"]] = (output["node"],)
    formless = None
    if form is None and model.state != OTSState.NONE:
        # A jurisdiction with no manifest form (no income tax) still has its
        # public output lines. Rust authenticates the jurisdiction against the
        # verified manifest and admits only its own input-free nodes.
        formless = model.state.value
        form_name = STATE_FORM_NAMES[model.state]
        for field, line in state_output_lines(model.state, year).items():
            available_outputs[field] = (_state_output_node(form_name, line),)
    if "state_total_tax" in available_outputs:
        available_outputs["total_tax"] += available_outputs["state_total_tax"]

    return (
        graph,
        {
            "year": year,
            "status": FILING_STATUS_MAP[model.filing_status],
            "require": require,
            "state": state,
            "formless": formless,
            "routes": {
                name: federal_nodes_for(name, year) for name in NATURAL_TO_NODES
            },
        },
        available_outputs,
    )


def _details(model: TaxReturnInput) -> dict:
    itemized = model.federal_itemized
    return {
        "itemized": (
            {"regular": _bits(itemized.regular_tax), "amt": _bits(itemized.amt)}
            if itemized is not None
            else None
        ),
        "dependents": model.num_dependents,
        "ctc_dependents": model.num_ctc_dependents,
        "apart_last_six_months": model.apart_last_six_months,
        "separation_agreement_or_decree": model.separation_agreement_or_decree,
        "separate_homes_at_year_end": model.separate_homes_at_year_end,
        "eic_children": model.num_eitc_children,
        "eic_eligible": model.eitc_eligible,
        "deduction_choice": int(DEDUCTION_CHOICE_ENCODING[model.standard_or_itemized]),
        "filer_65": model.filer_65_or_older,
        "spouse_65": model.spouse_65_or_older,
        "filer_blind": model.filer_blind,
        "spouse_blind": model.spouse_blind,
        "filer_claimable": model.filer_claimable_as_dependent,
        "spouse_claimable": model.spouse_claimable_as_dependent,
        "lived_with_spouse": bool(model.lived_with_spouse),
        "sstb": bool(model.qbi_is_sstb),
        "split": model.splits_self_employment,
    }


def _amount(value: float | None) -> float:
    return 0.0 if value is None else value


def _raw(model: TaxReturnInput, names, original_ordinary: float) -> list:
    """List the raw amounts, and on a return split by spouse the filer's own two.

    The preparation computes the household business income from the pair, as
    the model does, so a split return sends no household total; it reads the
    filer's covered wages as given.
    """
    values = {
        name: original_ordinary
        if name == "ordinary_dividends"
        else _amount(getattr(model, name))
        for name in names
    }
    if model.splits_self_employment:
        values.pop("self_employment_income", None)
        values["schedule_se_filer_profit"] = model.filer_self_employment_income
        values["schedule_se_ss_wages"] = _amount(model.filer_social_security_wages)
    return [[name, _bits(values[name])] for name in sorted(values)]


def solve_row(
    model: TaxReturnInput,
    *,
    original_ordinary: float,
    outputs: tuple[str, ...],
    axis: str,
    target: Fraction,
    tolerance: Fraction,
    seed: float,
    domain: tuple[float, float],
    proposal: float | None = None,
    proposal_note: str | None = None,
    phase: str | None = None,
) -> dict:
    """Solve one validated return exactly, searching outward from ``seed``.

    State facts are already attached to the model. Every amount the model
    holds as set is sent as supplied, as public evaluation of the same model
    reads it. ``proposal`` is an untrusted candidate tried after the seed and
    before the search, accepted only by the same exact trial and replay.
    """
    supplied = set(model.model_fields_set)
    graph, base, _ = _row(model, supplied)
    request = base | {
        "raw": _raw(model, supplied & _AMOUNTS, original_ordinary),
        "details": _details(model),
        "outputs": list(outputs),
        "bounds": [_bits(bound)["bits"] for bound in domain],
        "seed": _bits(seed)["bits"],
        # Any float, even non-finite: the native side refuses one outside
        # the domain. None means the float solver gave no proposal.
        "proposal": None if proposal is None else struct.pack(">d", proposal).hex(),
        "proposal_note": proposal_note if proposal is None else None,
        "phase": phase,
        "axis": axis,
        "target": _ratio(target),
        "tolerance": _ratio(tolerance),
        "work": 1 << 40,
    }
    return json.loads(_native()(graph, json.dumps(request, allow_nan=False)))


def run(
    *args,
    qa_bounds: tuple[float, float] | None = None,
    qa_tolerance: float = 0.0,
    qa_work: int = (1 << 32),
    qa_outputs: tuple[str, ...] | None = None,
    qa_model: TaxReturnInput | None = None,
    qa_acknowledge_normalized: bool = False,
    **kwargs,
) -> dict:
    """Run a checked point or bounded solve through the feature-gated adapter."""
    if len(args) > len(_SIGNATURE.parameters) or len(kwargs) > len(
        _SIGNATURE.parameters
    ):
        raise ValueError("Too many private federal inputs")
    bound = _SIGNATURE.bind(*args, **kwargs)
    supplied = {name for name in bound.arguments if name in _MODEL_FIELDS}
    effect = dict(bound.arguments)
    bound.apply_defaults()
    options = bound.arguments
    if qa_model is not None:
        if (
            not isinstance(qa_model, TaxReturnInput)
            or qa_acknowledge_normalized is not True
        ):
            raise ValueError(
                "A prebuilt model needs explicit provenance acknowledgment"
            )
        if supplied - {"year"} or (
            "year" in supplied and options["year"] != qa_model.year.value
        ):
            raise ValueError("Model and raw row fields cannot be combined")
        supplied = {name for name in _MODEL_FIELDS if name in qa_model.model_fields_set}
        fields = _copy_fields({name: getattr(qa_model, name) for name in _MODEL_FIELDS})
        provenance = "normalized_model"
    else:
        fields = _copy_fields(
            {name: value for name, value in effect.items() if name in _MODEL_FIELDS}
        )
        provenance = "raw_arguments"

    # Validate the original ordinary amount independently, even if another
    # validated field will subsequently lift it in the copied model.
    ordinary_default = _MODEL_FIELDS["ordinary_dividends"].get_default()
    original_ordinary = _ORDINARY.validate_python(
        fields.get("ordinary_dividends", ordinary_default)
    )
    if "ordinary_dividends" in fields:
        fields["ordinary_dividends"] = original_ordinary
    model = TaxReturnInput.model_validate(fields)
    if model.year.value not in _NATURAL_SOLVE_YEARS:
        raise ValueError("Private natural solve accepts only 2024/2025 inputs")
    if (qa_model and qa_model._state_facts) or (
        model.state == OTSState.NONE
        and (
            model.state_adjustment
            or model.dependent_exemptions
            or options["state_facts"] is not None
        )
    ):
        raise ValueError("Private natural solve accepts only federal inputs")
    if model.state != OTSState.NONE:
        _graph_facts(model, options["state_facts"], options["allow_unvalidated"])
        _require_supported_inputs_before_invariants((model,))
    graph, base, available_outputs = _row(model, supplied)

    outputs = qa_outputs
    if outputs is None:
        output = options["output"]
        if output not in available_outputs:
            raise ValueError("Unsupported private natural output")
        outputs = available_outputs[output]
    if (
        not isinstance(outputs, tuple)
        or not 1 <= len(outputs) <= 16
        or any(not isinstance(output, str) or len(output) > 128 for output in outputs)
    ):
        raise ValueError("Unsupported private federal output shape")
    bounds = None
    if qa_bounds is not None:
        if not isinstance(qa_bounds, tuple) or len(qa_bounds) != 2:
            raise ValueError("Private natural solve requires two bounds")
        for bound_value in qa_bounds:
            _bound_scalar(bound_value)
        bounds = tuple(
            _bits(_FLOAT.validate_python(bound))["bits"] for bound in qa_bounds
        )
    if type(qa_work) is not int or not 0 <= qa_work < 1 << 64:
        raise ValueError("Invalid private solve work allowance")

    axis = options["for_input"]
    if not isinstance(axis, str) or len(axis) > 64:
        raise ValueError("Unsupported private federal solve axis")
    source_names = _AMOUNTS if qa_model is not None else supplied & _AMOUNTS
    raw = _raw(model, source_names, original_ordinary)
    details = _details(model)
    _bound_scalar(options["target_tax"])
    _bound_scalar(qa_tolerance)
    target = _bits(_FLOAT.validate_python(options["target_tax"]))
    tolerance = _bits(_FLOAT.validate_python(qa_tolerance))
    request = base | {
        "raw": raw,
        "details": details,
        "outputs": outputs,
        "bounds": bounds,
        "axis": axis,
        "target": target,
        "tolerance": tolerance,
        "work": qa_work,
    }
    reply = json.loads(_native()(graph, json.dumps(request, allow_nan=False)))
    reply["supplied"] = sorted(supplied)
    reply["provenance"] = provenance
    return reply

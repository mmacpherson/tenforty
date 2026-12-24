"""Shadow comparison of Python vs private Rust return preparation (tenforty-6j67.3).

Compares today's Python graph preparation against the private manifest-driven
Rust shadow preparer (`graphlib._qa_shadow_prepare`) on a focused sample across
2024 and 2025:
  - Federal child counts (omitted, explicit zero, active, refusal)
  - Ohio joint qualifying-income boolean (omitted, explicit False, active True, refusal)
  - Indiana required county (omitted, explicit 0, active 29, out-of-range invariant refusal)
  - New York notices & conventions (omitted, explicit 0, active, MFS conventions, refusal)
  - Michigan notices (omitted, explicit 0, active interest, refusal)
  - Pennsylvania state_wages presence flag (omitted, explicit 0, active)

Compares preparation only (normalized inputs, presence flags, bound facts,
exact amounts, assumption IDs, and error kind/stage/field) — never expected tax
values. Every difference between Python and manifest-driven Rust is recorded
honestly with its cause rather than papered over.
"""

from __future__ import annotations

import json
from copy import deepcopy
from fractions import Fraction
from typing import Any

import pytest
from pydantic import ValidationError

from tenforty import (
    UnsupportedInputError,
    UnsupportedReturnError,
    evaluate_return,
    state_facts,
)
from tenforty.backends.graph import (
    _fact_node_values,
    _form_for,
    _natural_values,
)
from tenforty.errors import GraphInputError
from tenforty.graphlib import graphlib as native_graphlib
from tenforty.mappings import state_natural_to_node
from tenforty.models import OTSFilingStatus, OTSState, OTSYear, TaxReturnInput


class ShadowComparisonError(AssertionError):
    """Raised when structural comparison invariants fail (e.g. dropped/duplicate case)."""


def _format_exact_number(value: float | int | bool) -> str:
    if isinstance(value, bool):
        return "1" if value else "0"
    frac = Fraction(str(float(value))) if isinstance(value, float) else Fraction(value)
    if frac.denominator == 1:
        return str(frac.numerator)
    return f"{frac.numerator}/{frac.denominator}"


def _build_state_facts_model(jurisdiction: str, raw: dict[str, Any]) -> Any:
    if not raw:
        return None
    model_cls = getattr(state_facts, jurisdiction)
    return model_cls(**raw)


def _normalize_python_error(exc: Exception, jurisdiction: str) -> dict[str, str]:
    if isinstance(exc, UnsupportedInputError):
        kind = exc.code or "unsupported_input"
        field = (
            exc.identifier
            if kind == "invariant_failed" and exc.identifier
            else _infer_error_field(str(exc), jurisdiction, kind)
        )
        return {"kind": kind, "stage": "prepare", "field": field, "message": str(exc)}
    if isinstance(exc, UnsupportedReturnError):
        return {
            "kind": "unsupported_return",
            "stage": "prepare",
            "field": "state",
            "message": str(exc),
        }
    if isinstance(exc, GraphInputError):
        kind = (
            "invariant_violation"
            if exc.kind == "invariant_violation" or "county_code" in str(exc)
            else exc.kind or "unsupported_input"
        )
        field = (
            "in_county_code_on_chart"
            if "county_code" in str(exc)
            else (exc.node or "input")
        )
        return {"kind": kind, "stage": "prepare", "field": field, "message": str(exc)}
    if isinstance(exc, (ValidationError, ValueError)):
        return {
            "kind": "unsupported_input",
            "stage": "prepare",
            "field": _infer_error_field(str(exc), jurisdiction, "unsupported_input"),
            "message": str(exc),
        }
    return {
        "kind": f"unexpected:{type(exc).__name__}",
        "stage": "prepare",
        "field": "unknown",
        "message": str(exc),
    }


def _infer_error_field(message: str, jurisdiction: str, kind: str) -> str:
    if "spouses_both_have_qualifying_income" in message:
        return f"state_facts.{jurisdiction}.spouses_both_have_qualifying_income"
    if "county_code" in message:
        return f"state_facts.{jurisdiction}.county_code"
    if "taxable_other_income" in message:
        return f"state_facts.{jurisdiction}.taxable_other_income"
    if "num_ctc_dependents" in message:
        return "num_ctc_dependents"
    return kind


def build_shadow_cases() -> list[dict[str, Any]]:
    """Build deterministic shadow-preparation sample covering 2024 and 2025."""
    cases: list[dict[str, Any]] = []

    def add(
        case_id: str,
        family: str,
        year: int,
        jurisdiction: str,
        status: str,
        naturals: dict[str, Any],
        sf: dict[str, Any] | None = None,
        *,
        standard_or_itemized: str = "Auto",
    ) -> None:
        cases.append(
            {
                "case_id": case_id,
                "family": family,
                "year": year,
                "jurisdiction": jurisdiction,
                "status": status,
                "standard_or_itemized": standard_or_itemized,
                "naturals": dict(naturals),
                "state_facts": dict(sf or {}),
            }
        )

    for year in (2024, 2025):
        # 1. Federal child counts: omitted, explicit zero, active, refusal
        add(
            f"fed_ctc_omitted_{year}",
            "federal_child_counts",
            year,
            "US",
            "Married/Joint",
            {"w2_income": 100_000, "num_dependents": 2},
        )
        add(
            f"fed_ctc_zero_{year}",
            "federal_child_counts",
            year,
            "US",
            "Married/Joint",
            {"w2_income": 100_000, "num_dependents": 2, "num_ctc_dependents": 0},
        )
        add(
            f"fed_ctc_active_{year}",
            "federal_child_counts",
            year,
            "US",
            "Married/Joint",
            {"w2_income": 100_000, "num_dependents": 2, "num_ctc_dependents": 1},
        )
        add(
            f"fed_ctc_refusal_{year}",
            "federal_child_counts",
            year,
            "US",
            "Married/Joint",
            {"w2_income": 100_000, "num_dependents": 1, "num_ctc_dependents": 2},
        )

        # 2. Ohio joint qualifying-income boolean: omitted (refusal), False, True, inapplicable refusal
        add(
            f"oh_joint_omitted_{year}",
            "oh_joint_boolean",
            year,
            "OH",
            "Married/Joint",
            {"w2_income": 100_000},
        )
        add(
            f"oh_joint_false_{year}",
            "oh_joint_boolean",
            year,
            "OH",
            "Married/Joint",
            {"w2_income": 100_000},
            {"spouses_both_have_qualifying_income": False},
        )
        add(
            f"oh_joint_true_{year}",
            "oh_joint_boolean",
            year,
            "OH",
            "Married/Joint",
            {"w2_income": 100_000},
            {"spouses_both_have_qualifying_income": True},
        )
        add(
            f"oh_joint_inapplicable_{year}",
            "oh_joint_boolean",
            year,
            "OH",
            "Single",
            {"w2_income": 100_000},
            {"spouses_both_have_qualifying_income": True},
        )

        # 3. Indiana required county: omitted (refusal), explicit 0, active 29, invariant refusal 95
        add(
            f"in_county_omitted_{year}",
            "in_required_county",
            year,
            "IN",
            "Single",
            {"w2_income": 80_000},
        )
        add(
            f"in_county_zero_{year}",
            "in_required_county",
            year,
            "IN",
            "Single",
            {"w2_income": 80_000},
            {"county_code": 0},
        )
        add(
            f"in_county_active_{year}",
            "in_required_county",
            year,
            "IN",
            "Single",
            {"w2_income": 80_000},
            {"county_code": 29},
        )
        add(
            f"in_county_refusal_{year}",
            "in_required_county",
            year,
            "IN",
            "Single",
            {"w2_income": 80_000},
            {"county_code": 95},
        )

        # 4. New York notices & conventions: omitted, explicit 0, active 414h, MFS conventions, refusal
        add(
            f"ny_omitted_{year}",
            "ny_notices",
            year,
            "NY",
            "Single",
            {"w2_income": 90_000},
        )
        add(
            f"ny_414h_zero_{year}",
            "ny_notices",
            year,
            "NY",
            "Single",
            {"w2_income": 90_000},
            {"public_employee_414h_contributions": 0},
        )
        add(
            f"ny_414h_active_{year}",
            "ny_notices",
            year,
            "NY",
            "Single",
            {"w2_income": 90_000},
            {"public_employee_414h_contributions": 2_500},
        )
        add(
            f"ny_mfs_conventions_{year}",
            "ny_notices",
            year,
            "NY",
            "Married/Sep",
            {"w2_income": 90_000},
        )
        add(
            f"ny_sch1_refusal_{year}",
            "ny_notices",
            year,
            "NY",
            "Single",
            {"w2_income": 90_000, "schedule_1_income": 500},
        )

        # 5. Michigan notices: omitted, explicit 0, active interest, refusal
        add(
            f"mi_omitted_{year}",
            "mi_notices",
            year,
            "MI",
            "Single",
            {"w2_income": 90_000},
        )
        add(
            f"mi_interest_zero_{year}",
            "mi_notices",
            year,
            "MI",
            "Single",
            {"w2_income": 90_000, "taxable_interest": 0},
        )
        add(
            f"mi_interest_active_{year}",
            "mi_notices",
            year,
            "MI",
            "Single",
            {"w2_income": 90_000, "taxable_interest": 5_000},
        )
        add(
            f"mi_sch1_refusal_{year}",
            "mi_notices",
            year,
            "MI",
            "Single",
            {"w2_income": 90_000, "schedule_1_income": 500},
        )

        # 6. Pennsylvania presence flag probe: omitted, explicit 0, active
        add(
            f"pa_wages_omitted_{year}",
            "pa_presence_flag",
            year,
            "PA",
            "Single",
            {"w2_income": 75_000},
        )
        add(
            f"pa_wages_zero_{year}",
            "pa_presence_flag",
            year,
            "PA",
            "Single",
            {"w2_income": 75_000},
            {"state_wages": 0},
        )
        add(
            f"pa_wages_active_{year}",
            "pa_presence_flag",
            year,
            "PA",
            "Single",
            {"w2_income": 75_000},
            {"state_wages": 70_000},
        )

    return cases


def run_python_shadow(cases: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Run today's Python preparation + evaluation on each shadow case."""
    rows: list[dict[str, Any]] = []
    for case in cases:
        jurisdiction = case["jurisdiction"]
        state_arg = None if jurisdiction == "US" else jurisdiction
        try:
            sf_model = _build_state_facts_model(jurisdiction, case["state_facts"])
            res = evaluate_return(
                year=case["year"],
                state=state_arg,
                filing_status=case["status"],
                standard_or_itemized=case["standard_or_itemized"],
                state_facts=sf_model,
                backend="graph",
                **case["naturals"],
            )
            # Reconstruct the exact prepared inputs/presence/bound facts from Python's
            # own preparation helpers on the validated TaxReturnInput.
            tax_input = TaxReturnInput(
                year=OTSYear(case["year"]),
                state=None if state_arg is None else OTSState(state_arg),
                filing_status=OTSFilingStatus(case["status"]),
                standard_or_itemized=case["standard_or_itemized"],
                **case["naturals"],
            )
            if sf_model is not None:
                tax_input = tax_input.model_copy(
                    update={"_state_facts": dict(sf_model.supplied())}
                )

            form = _form_for(tax_input.state, case["year"])
            presence_nodes = (
                {
                    f["presence_node"]
                    for f in form["facts"]
                    if f["kind"] == "state" and "presence_node" in f
                }
                if form
                else set()
            )
            raw_fact_vals = _fact_node_values(tax_input)
            normalized_inputs = {
                node: _format_exact_number(val)
                for node, val in raw_fact_vals.items()
                if node not in presence_nodes
            }
            presence_flags = {
                node: _format_exact_number(val)
                for node, val in raw_fact_vals.items()
                if node in presence_nodes
            }

            bound_facts: dict[str, str] = {}
            if form is not None:
                bound_by_node = {
                    f["node"]: f for f in form["facts"] if f["kind"] == "bound"
                }
                nat_vals = _natural_values(tax_input)
                state_map = state_natural_to_node(tax_input.state, case["year"])
                for nat_name, val in nat_vals.items():
                    if val is None:
                        continue
                    node = state_map.get(nat_name)
                    if node is None or node not in bound_by_node:
                        continue
                    bf = bound_by_node[node]
                    if not any(
                        p["status"] == tax_input.filing_status.value
                        for p in bf["policies"]
                    ):
                        continue
                    if val != 0 or nat_name in tax_input.model_fields_set:
                        bound_facts[node] = _format_exact_number(val)

            exact_amounts = {**normalized_inputs, **presence_flags, **bound_facts}
            rows.append(
                {
                    "case_id": case["case_id"],
                    "outcome": "ok",
                    "normalized_inputs": normalized_inputs,
                    "presence_flags": presence_flags,
                    "bound_facts": bound_facts,
                    "exact_amounts": exact_amounts,
                    "assumptions": sorted(a.id for a in res.assumptions),
                }
            )
        except Exception as exc:
            rows.append(
                {
                    "case_id": case["case_id"],
                    "outcome": "error",
                    "error": _normalize_python_error(exc, jurisdiction),
                }
            )
    return rows


def run_rust_shadow(cases: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Run the private manifest-driven Rust shadow preparer on each case."""
    rows: list[dict[str, Any]] = []
    for case in cases:
        payload = {
            "year": case["year"],
            "jurisdiction": case["jurisdiction"],
            "status": case["status"],
            "standard_or_itemized": case["standard_or_itemized"],
            "naturals": case["naturals"],
            "supplied_naturals": sorted(case["naturals"].keys()),
            "state_facts": case["state_facts"],
            "eitc_determined": False,
        }
        raw = native_graphlib._qa_shadow_prepare(json.dumps(payload))
        parsed = json.loads(raw)
        parsed["case_id"] = case["case_id"]
        rows.append(parsed)
    return rows


def _index_unique(side: str, rows: list[dict[str, Any]]) -> dict[str, dict[str, Any]]:
    indexed: dict[str, dict[str, Any]] = {}
    for row in rows:
        cid = row.get("case_id")
        if not isinstance(cid, str):
            raise ShadowComparisonError(f"{side} row missing case_id: {row!r}")
        if cid in indexed:
            raise ShadowComparisonError(f"Duplicate {side} case_id: {cid}")
        indexed[cid] = row
    return indexed


def compare_shadow_runs(
    cases: list[dict[str, Any]],
    py_rows: list[dict[str, Any]],
    rs_rows: list[dict[str, Any]],
) -> dict[str, Any]:
    """Compare Python and Rust shadow preparation; fail closed on dropped/dup rows."""
    expected_ids = [c["case_id"] for c in cases]
    if len(expected_ids) != len(set(expected_ids)):
        raise ShadowComparisonError("Duplicate case_id in case matrix")
    expected_set = set(expected_ids)

    py_by_id = _index_unique("python", py_rows)
    rs_by_id = _index_unique("rust", rs_rows)

    for side, found in (("python", set(py_by_id)), ("rust", set(rs_by_id))):
        missing = sorted(expected_set - found)
        extra = sorted(found - expected_set)
        if missing:
            raise ShadowComparisonError(
                f"Dropped {len(missing)} {side} case(s): {missing[:5]}"
            )
        if extra:
            raise ShadowComparisonError(f"Unexpected {side} case(s): {extra[:5]}")

    outcome_diffs: list[dict[str, Any]] = []
    error_diffs: list[dict[str, Any]] = []
    binding_diffs: list[dict[str, Any]] = []
    assumption_diffs: list[dict[str, Any]] = []

    for case in cases:
        cid = case["case_id"]
        py = py_by_id[cid]
        rs = rs_by_id[cid]

        if py["outcome"] != rs["outcome"]:
            outcome_diffs.append(
                {
                    "case_id": cid,
                    "family": case["family"],
                    "year": case["year"],
                    "jurisdiction": case["jurisdiction"],
                    "python": py,
                    "rust": rs,
                }
            )
            continue

        if py["outcome"] == "error":
            pe = py["error"]
            re = rs["error"]
            if (pe["kind"], pe["stage"], pe["field"]) != (
                re["kind"],
                re["stage"],
                re["field"],
            ):
                error_diffs.append(
                    {
                        "case_id": cid,
                        "family": case["family"],
                        "year": case["year"],
                        "jurisdiction": case["jurisdiction"],
                        "python_error": pe,
                        "rust_error": re,
                    }
                )
            continue

        for section in (
            "normalized_inputs",
            "presence_flags",
            "bound_facts",
            "exact_amounts",
        ):
            if py[section] != rs[section]:
                binding_diffs.append(
                    {
                        "case_id": cid,
                        "family": case["family"],
                        "year": case["year"],
                        "jurisdiction": case["jurisdiction"],
                        "section": section,
                        "python": py[section],
                        "rust": rs[section],
                    }
                )

        py_a = set(py["assumptions"])
        rs_a = set(rs["assumptions"])
        if py_a != rs_a:
            assumption_diffs.append(
                {
                    "case_id": cid,
                    "family": case["family"],
                    "year": case["year"],
                    "jurisdiction": case["jurisdiction"],
                    "python_only": sorted(py_a - rs_a),
                    "rust_only": sorted(rs_a - py_a),
                }
            )

    return {
        "total_cases": len(cases),
        "outcome_diffs": outcome_diffs,
        "error_diffs": error_diffs,
        "binding_diffs": binding_diffs,
        "assumption_diffs": assumption_diffs,
    }


# ---------------------------------------------------------------------------
# Planted-fault tests (proving comparison is not vacuous)
# ---------------------------------------------------------------------------


def _minimal_shadow_pair() -> tuple[list[dict], list[dict], list[dict]]:
    cases = [
        {
            "case_id": "ny_mfs_2025",
            "family": "ny_notices",
            "year": 2025,
            "jurisdiction": "NY",
            "status": "Married/Sep",
            "standard_or_itemized": "Auto",
            "naturals": {"w2_income": 90_000},
            "state_facts": {},
        },
        {
            "case_id": "in_county_2025",
            "family": "in_required_county",
            "year": 2025,
            "jurisdiction": "IN",
            "status": "Single",
            "standard_or_itemized": "Auto",
            "naturals": {"w2_income": 80_000},
            "state_facts": {"county_code": 29},
        },
    ]
    rows = [
        {
            "case_id": "ny_mfs_2025",
            "outcome": "ok",
            "normalized_inputs": {},
            "presence_flags": {},
            "bound_facts": {},
            "exact_amounts": {},
            "assumptions": [
                "ny.household_credit.separate_spouse_not_supplied",
                "ny.itemized_deductions.separate_spouse_consistent",
            ],
        },
        {
            "case_id": "in_county_2025",
            "outcome": "ok",
            "normalized_inputs": {"in_it40_County": "29"},
            "presence_flags": {},
            "bound_facts": {},
            "exact_amounts": {"in_it40_County": "29"},
            "assumptions": [],
        },
    ]
    return cases, deepcopy(rows), deepcopy(rows)


def test_shadow_comparator_rejects_dropped_case() -> None:
    """Planted fault: dropping any case on either side fails closed."""
    cases, py_rows, rs_rows = _minimal_shadow_pair()
    with pytest.raises(ShadowComparisonError, match="Dropped 1 rust case"):
        compare_shadow_runs(cases, py_rows, rs_rows[:-1])
    with pytest.raises(ShadowComparisonError, match="Dropped 1 python case"):
        compare_shadow_runs(cases, py_rows[1:], rs_rows)


def test_shadow_comparator_detects_swapped_binding() -> None:
    """Planted fault: swapping a bound/state node target or exact amount is caught."""
    cases, py_rows, rs_rows = _minimal_shadow_pair()
    assert compare_shadow_runs(cases, py_rows, rs_rows)["binding_diffs"] == []

    rs_rows[1]["normalized_inputs"] = {"in_it40_OtherNode": "29"}
    rs_rows[1]["exact_amounts"] = {"in_it40_OtherNode": "29"}
    diff = compare_shadow_runs(cases, py_rows, rs_rows)
    assert len(diff["binding_diffs"]) == 2
    assert {d["section"] for d in diff["binding_diffs"]} == {
        "normalized_inputs",
        "exact_amounts",
    }


def test_shadow_comparator_detects_lost_assumption() -> None:
    """Planted fault: stripping a shared assumption ID is detected."""
    cases, py_rows, rs_rows = _minimal_shadow_pair()
    assert compare_shadow_runs(cases, py_rows, rs_rows)["assumption_diffs"] == []

    rs_rows[0]["assumptions"].remove(
        "ny.itemized_deductions.separate_spouse_consistent"
    )
    diff = compare_shadow_runs(cases, py_rows, rs_rows)
    assert len(diff["assumption_diffs"]) == 1
    assert diff["assumption_diffs"][0]["python_only"] == [
        "ny.itemized_deductions.separate_spouse_consistent"
    ]


# ---------------------------------------------------------------------------
# Live Python vs private Rust shadow comparison across 2024 & 2025
# ---------------------------------------------------------------------------


@pytest.mark.requires_graph
def test_live_shadow_preparation_sample() -> None:
    """Compare Python vs manifest-driven Rust on the full 2024/2025 sample."""
    cases = build_shadow_cases()
    py_rows = run_python_shadow(cases)
    rs_rows = run_rust_shadow(cases)

    report = compare_shadow_runs(cases, py_rows, rs_rows)
    assert report["total_cases"] == len(cases)

    # 1. All state-declared normalized inputs, presence flags, bound facts, and
    # exact amounts must match 100% between Python and manifest-driven Rust.
    assert report["binding_diffs"] == [], report["binding_diffs"]

    # 2. All state refusals (OH omitted/inapplicable, IN omitted/invariant 95,
    # NY & MI required_when) must match on (kind, stage, field).
    assert report["error_diffs"] == [], report["error_diffs"]

    # 3. Documented outcome difference: federal child-count validation
    # (`num_ctc_dependents > num_dependents`) currently lives only in Python
    # `TaxReturnInput` and is not yet in the Haskell manifest.
    assert {d["case_id"] for d in report["outcome_diffs"]} == {
        "fed_ctc_refusal_2024",
        "fed_ctc_refusal_2025",
    }

    # 4. Documented assumption differences: rules that still live only in Python
    # `state_facts.py` (not yet emitted in manifest.json), plus NY MFS conventions
    # that DO match on both sides.
    rust_only_all = {aid for d in report["assumption_diffs"] for aid in d["rust_only"]}
    assert rust_only_all == set(), f"Unexpected Rust-only assumptions: {rust_only_all}"

    # Verify non-vacuous live planted-fault on shared NY MFS manifest convention:
    # ny.itemized_deductions.separate_spouse_consistent is shared before mutation,
    # and removing it from Rust surfaces it in python_only.
    pre_mfs = next(
        d
        for d in report["assumption_diffs"]
        if d["case_id"] == "ny_mfs_conventions_2025"
    )
    assert (
        "ny.itemized_deductions.separate_spouse_consistent"
        not in pre_mfs["python_only"]
    )
    mutated_rs = deepcopy(rs_rows)
    mfs_row = next(r for r in mutated_rs if r["case_id"] == "ny_mfs_conventions_2025")
    assert "ny.itemized_deductions.separate_spouse_consistent" in mfs_row["assumptions"]
    mfs_row["assumptions"].remove("ny.itemized_deductions.separate_spouse_consistent")
    post = compare_shadow_runs(cases, py_rows, mutated_rs)
    post_mfs = next(
        d for d in post["assumption_diffs"] if d["case_id"] == "ny_mfs_conventions_2025"
    )
    assert (
        "ny.itemized_deductions.separate_spouse_consistent" in post_mfs["python_only"]
    )

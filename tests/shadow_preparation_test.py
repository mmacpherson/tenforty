"""Shadow comparison of Python vs private Rust return preparation (tenforty-6j67.3).

Compares today's Python graph preparation against the private manifest-driven
Rust shadow preparer (`graphlib._qa_shadow_prepare`) on a focused sample across
2024 and 2025:
  - Federal child counts (omitted, explicit zero, active, refusal)
  - Federal retirement income (explicit zeros, active amounts)
  - Ohio joint qualifying-income boolean (omitted, explicit False, active True, refusal)
  - Indiana required county (omitted, explicit 0, active 29, out-of-range invariant refusal)
  - New York notices & conventions (omitted, explicit 0, active, MFS conventions, refusal)
  - Michigan notices (omitted, explicit 0, active interest, refusal)
  - Pennsylvania state_wages presence flag (omitted, explicit 0, active)

Captures the actual `(node, value)` calls Python's `_input_runtime` passes to
`_ExactRuntime` via a transparent spy wrapper (no reimplemented preparation
logic in tests, no edits to shipped Python code), and compares only structured
exception attributes (never substring-inferred from error messages). Every
difference between Python and manifest-driven Rust is recorded honestly with
its cause rather than papered over.
"""

from __future__ import annotations

import json
from copy import deepcopy
from fractions import Fraction
from typing import Any
from unittest.mock import patch

import pytest
from pydantic import ValidationError

from tenforty import (
    UnsupportedInputError,
    UnsupportedReturnError,
    evaluate_return,
    state_facts,
)
from tenforty.backends.graph import _form_for
from tenforty.errors import GraphInputError
from tenforty.graphlib import graphlib as native_graphlib
from tenforty.models import OTSState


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


def _extract_python_error(exc: Exception) -> dict[str, str | None]:
    """Extract only structured fields carried by the Python exception (no message parsing)."""
    if isinstance(exc, UnsupportedInputError):
        return {
            "type": "UnsupportedInputError",
            "kind": exc.code,
            "stage": "prepare",
            "field": exc.identifier,
            "message": str(exc),
        }
    if isinstance(exc, UnsupportedReturnError):
        return {
            "type": "UnsupportedReturnError",
            "kind": exc.code,
            "stage": "prepare",
            "field": exc.identifier,
            "message": str(exc),
        }
    if isinstance(exc, GraphInputError):
        return {
            "type": "GraphInputError",
            "kind": exc.kind,
            "stage": "prepare",
            "field": exc.node,
            "message": str(exc),
        }
    if isinstance(exc, ValidationError):
        errors = exc.errors()
        loc = errors[0].get("loc") if errors else ()
        field = ".".join(str(part) for part in loc) if loc else None
        return {
            "type": "ValidationError",
            "kind": "validation_error",
            "stage": "prepare",
            "field": field,
            "message": str(exc),
        }
    return {
        "type": type(exc).__name__,
        "kind": None,
        "stage": "prepare",
        "field": None,
        "message": str(exc),
    }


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
        # 0. Joint self-employment: split by spouse, and the household total
        add(
            f"fed_se_split_{year}",
            "federal_self_employment",
            year,
            "US",
            "Married/Joint",
            {
                "w2_income": 150_000,
                "filer_self_employment_income": 150_000,
                "spouse_self_employment_income": 20_000.25,
                "filer_social_security_wages": 150_000,
                "spouse_social_security_wages": 0,
            },
        )
        add(
            f"fed_se_household_{year}",
            "federal_self_employment",
            year,
            "US",
            "Married/Joint",
            {"w2_income": 150_000, "self_employment_income": 170_000.25},
        )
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
        # Special-rate gains: Schedule D lines 18 and 19, parts of line 8a.
        add(
            f"fed_special_gains_{year}",
            "federal_special_gains",
            year,
            "US",
            "Single",
            {
                "w2_income": 100_000,
                "long_term_capital_gains": 50_000,
                "collectibles_gain": 20_000,
                "unrecaptured_section_1250_gain": 10_000,
            },
        )

        # 1b. Federal retirement income: explicit zeros, active amounts
        add(
            f"fed_retirement_zero_{year}",
            "federal_retirement_income",
            year,
            "US",
            "Single",
            {
                "w2_income": 30_000,
                "social_security_benefits": 0,
                "ira_distributions": 0,
                "taxable_ira_distributions": 0,
                "pensions": 0,
                "taxable_pensions": 0,
                "unemployment_compensation": 0,
            },
        )
        add(
            f"fed_retirement_active_{year}",
            "federal_retirement_income",
            year,
            "US",
            "Married/Sep",
            {
                "w2_income": 30_000,
                "social_security_benefits": 18_000,
                "ira_distributions": 10_000,
                "taxable_ira_distributions": 6_000,
                "pensions": 12_000,
                "taxable_pensions": 12_000,
                "unemployment_compensation": 3_000,
                "lived_with_spouse": False,
            },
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


class _ExactRuntimeSpy:
    """Transparent proxy over native `_ExactRuntime` capturing real `.set()` calls."""

    def __init__(
        self,
        real_cls: Any,
        recorded: dict[str, Any],
        graph: Any,
        filing_status: Any,
    ) -> None:
        self._inner = real_cls(graph, filing_status)
        self._recorded = recorded

    def set(self, node_name: str, value: Any) -> Any:
        self._recorded[node_name] = value
        return self._inner.set(node_name, value)

    def set_difference(self, node_name: str, left: Any, right: Any) -> Any:
        self._recorded[node_name] = left - right
        return self._inner.set_difference(node_name, left, right)

    def __getattr__(self, name: str) -> Any:
        return getattr(self._inner, name)


def run_python_shadow(cases: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Run today's Python preparation + evaluation and capture real runtime writes."""
    rows: list[dict[str, Any]] = []
    real_exact_runtime = native_graphlib._ExactRuntime

    for case in cases:
        jurisdiction = case["jurisdiction"]
        state_arg = None if jurisdiction == "US" else jurisdiction
        recorded_sets: dict[str, Any] = {}

        def _make_spy(
            graph: Any,
            filing_status: Any,
            *,
            _recorded: dict[str, Any] = recorded_sets,
        ) -> _ExactRuntimeSpy:
            return _ExactRuntimeSpy(real_exact_runtime, _recorded, graph, filing_status)

        try:
            sf_model = _build_state_facts_model(jurisdiction, case["state_facts"])
            with patch.object(native_graphlib, "_ExactRuntime", side_effect=_make_spy):
                res = evaluate_return(
                    year=case["year"],
                    state=state_arg,
                    filing_status=case["status"],
                    standard_or_itemized=case["standard_or_itemized"],
                    state_facts=sf_model,
                    backend="graph",
                    **case["naturals"],
                )

            # Classify the exact node writes Python actually handed to _ExactRuntime
            # by their manifest role (state fact, presence node, or bound fact).
            form = (
                _form_for(OTSState(state_arg), case["year"])
                if state_arg is not None
                else None
            )
            state_fact_nodes = (
                {f["node"] for f in form["facts"] if f["kind"] == "state"}
                if form
                else set()
            )
            presence_nodes = (
                {
                    f["presence_node"]
                    for f in form["facts"]
                    if f["kind"] == "state" and "presence_node" in f
                }
                if form
                else set()
            )
            bound_fact_nodes = (
                {f["node"] for f in form["facts"] if f["kind"] == "bound"}
                if form
                else set()
            )

            normalized_inputs = {
                node: _format_exact_number(val)
                for node, val in recorded_sets.items()
                if node in state_fact_nodes
            }
            presence_flags = {
                node: _format_exact_number(val)
                for node, val in recorded_sets.items()
                if node in presence_nodes
            }
            bound_facts = {
                node: _format_exact_number(val)
                for node, val in recorded_sets.items()
                if node in bound_fact_nodes
            }
            federal_inputs = {
                node: _format_exact_number(val)
                for node, val in recorded_sets.items()
                if node.startswith("us_")
            }

            rows.append(
                {
                    "case_id": case["case_id"],
                    "outcome": "ok",
                    "normalized_inputs": normalized_inputs,
                    "presence_flags": presence_flags,
                    "bound_facts": bound_facts,
                    "federal_inputs": federal_inputs,
                    "assumptions": sorted(a.id for a in res.assumptions),
                }
            )
        except Exception as exc:
            rows.append(
                {
                    "case_id": case["case_id"],
                    "outcome": "error",
                    "error": _extract_python_error(exc),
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

    paired_ok = 0
    paired_error = 0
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
            paired_error += 1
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

        paired_ok += 1
        for section in (
            "normalized_inputs",
            "presence_flags",
            "bound_facts",
            "federal_inputs",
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
        "paired_ok": paired_ok,
        "paired_error": paired_error,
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
            "federal_inputs": {},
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
            "federal_inputs": {},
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
    """Planted fault: swapping a bound/state node target or value is caught."""
    cases, py_rows, rs_rows = _minimal_shadow_pair()
    assert compare_shadow_runs(cases, py_rows, rs_rows)["binding_diffs"] == []

    rs_rows[1]["normalized_inputs"] = {"in_it40_OtherNode": "29"}
    diff = compare_shadow_runs(cases, py_rows, rs_rows)
    assert len(diff["binding_diffs"]) == 1
    assert diff["binding_diffs"][0]["section"] == "normalized_inputs"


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
    assert report["total_cases"] == 58
    assert report["paired_ok"] == 44
    assert report["paired_error"] == 14

    # 1. State-declared normalized_inputs and presence_flags captured from Python's
    # real _ExactRuntime.set() calls must match Rust 44/44 (0 diffs).
    state_input_and_presence_diffs = [
        d
        for d in report["binding_diffs"]
        if d["section"] in ("normalized_inputs", "presence_flags")
    ]
    assert state_input_and_presence_diffs == [], state_input_and_presence_diffs

    # Bound facts: both sides write a bound fact only when it is nonzero or the
    # caller passed its field, leaving an omitted one to Absence::Zero. The
    # agreement is not vacuous: PA wages reach line 1a on both sides.
    bound_diffs = [d for d in report["binding_diffs"] if d["section"] == "bound_facts"]
    assert bound_diffs == [], bound_diffs
    py_by_id = {row["case_id"]: row for row in py_rows}
    for year in (2024, 2025):
        for probe in ("omitted", "zero", "active"):
            assert py_by_id[f"pa_wages_{probe}_{year}"]["bound_facts"] == {
                "pa_40_L1a_gross_compensation": "75000"
            }
        assert py_by_id[f"ny_omitted_{year}"]["bound_facts"] == {}

    # Federal inputs (`us_*` nodes): the manifest's `federal` lowering reaches the
    # same nodes with the same values as Python's mapping on all 44 successes.
    # The agreement is not vacuous: the child counts, the W-2 fan-out and
    # interest each reach their nodes on both sides.
    fed_binding_diffs = [
        d for d in report["binding_diffs"] if d["section"] == "federal_inputs"
    ]
    assert fed_binding_diffs == [], fed_binding_diffs
    rs_by_id = {row["case_id"]: row for row in rs_rows}
    for year in (2024, 2025):
        retirement_fed = rs_by_id[f"fed_retirement_active_{year}"]["federal_inputs"]
        assert retirement_fed["us_1040_L6a_social_security_gross"] == "18000"
        assert retirement_fed["us_1040_L4b_ira_distributions_taxable"] == "6000"
        assert retirement_fed["us_1040_L5b_pensions_taxable"] == "12000"
        assert retirement_fed["us_schedule_1_L7_unemployment"] == "3000"
    for year in (2024, 2025):
        omitted_fed = rs_by_id[f"fed_ctc_omitted_{year}"]["federal_inputs"]
        zero_fed = rs_by_id[f"fed_ctc_zero_{year}"]["federal_inputs"]
        active_fed = rs_by_id[f"fed_ctc_active_{year}"]["federal_inputs"]
        interest_fed = rs_by_id[f"mi_interest_active_{year}"]["federal_inputs"]
        assert omitted_fed["us_form_8812_L1_num_qualifying_children"] == "2"
        assert "us_form_8812_L3_num_other_dependents" not in omitted_fed
        assert "us_form_8812_L1_num_qualifying_children" not in zero_fed
        assert zero_fed["us_form_8812_L3_num_other_dependents"] == "2"
        assert active_fed["us_form_8812_L1_num_qualifying_children"] == "1"
        assert active_fed["us_form_8812_L3_num_other_dependents"] == "1"
        assert omitted_fed["us_1040_L1a_wages"] == "100000"
        assert omitted_fed["us_form_8959_L1_medicare_wages"] == "100000"
        assert interest_fed["us_1040_L2b_taxable_interest"] == "5000"
        assert interest_fed["us_form_8960_L1_taxable_interest"] == "5000"
        split_fed = rs_by_id[f"fed_se_split_{year}"]["federal_inputs"]
        household_fed = rs_by_id[f"fed_se_household_{year}"]["federal_inputs"]
        assert split_fed["us_schedule_1_L3_business_income"] == "680001/4"
        assert split_fed["us_schedule_se_L2_business_profit"] == "150000"
        assert split_fed["us_form_8995_L1_qbi_business_1"] == "150000"
        assert split_fed["us_schedule_se_b_L2_business_profit"] == "80001/4"
        assert split_fed["us_form_8995_L2_qbi_business_2"] == "80001/4"
        assert split_fed["us_schedule_se_L5_w2_ss_wages"] == "150000"
        assert household_fed["us_schedule_1_L3_business_income"] == "680001/4"
        assert household_fed["us_schedule_se_L2_business_profit"] == "680001/4"
        assert "us_schedule_se_b_L2_business_profit" not in household_fed
        special_fed = rs_by_id[f"fed_special_gains_{year}"]["federal_inputs"]
        assert special_fed["us_schedule_d_L8a_long_term_totals"] == "50000"
        assert special_fed["us_schedule_d_L18_collectibles_28_rate_gain"] == "20000"
        assert (
            special_fed["us_schedule_d_L19_unrecaptured_section_1250_gain"] == "10000"
        )
        assert "us_schedule_d_L18_collectibles_28_rate_gain" not in omitted_fed

    # 2. Structured error comparison (no message-text inference): all 14
    # paired refusals match on (kind, stage, field). Both federal child-count
    # refusals are request validation errors with no field: Python's model
    # validator and the manifest's federal.invariants bound.
    assert report["error_diffs"] == []
    for row in (*py_rows, *rs_rows):
        if row["case_id"].startswith("fed_ctc_refusal_"):
            error = row["error"]
            assert (error["kind"], error["stage"], error["field"]) == (
                "validation_error",
                "prepare",
                None,
            )

    # 3. No outcome differences: both sides refuse the federal child-count case.
    assert report["outcome_diffs"] == []

    # The shadow compares manifest readers. These additional records
    # depend on the federal result or a Python input convention.
    active = "federal.form_8960.line_4.active_business"
    separate = "federal.form_1040.line_12e.spouse_not_itemizing"
    expected = {
        **{
            f"fed_ctc_{kind}": ["federal.form_2441.care_credit_excluded"]
            for kind in ("active", "zero", "omitted")
        },
        "fed_se_split": [active],
        "fed_se_household": [active, "federal.schedule_se.joint_one_schedule_se"],
        "fed_retirement_active": [separate],
        "ny_mfs_conventions": [separate],
        "oh_joint_true": ["oh.local_income_tax"],
        "oh_joint_false": ["oh.local_income_tax"],
        "pa_wages_omitted": ["pa.local_earned_income_tax"],
        "pa_wages_zero": ["pa.local_earned_income_tax"],
        "pa_wages_active": ["pa.local_earned_income_tax"],
    }
    assert {
        d["case_id"]: (d["python_only"], d["rust_only"])
        for d in report["assumption_diffs"]
    } == {
        f"{name}_{y}": (ids, []) for y in (2024, 2025) for name, ids in expected.items()
    }
    f8959 = "federal.form_8959.line_1.w2_box_1_used_as_box_5"
    ctc_all = "federal.schedule_8812.line_4.all_dependents_qualifying_children"
    retirement = "federal.retirement_distributions.no_additional_tax"
    ok_ids = [row["case_id"] for row in py_rows if row["outcome"] == "ok"]
    assert len(ok_ids) == 44
    for rows in (py_rows, rs_rows):
        for row in rows:
            if row["outcome"] != "ok":
                continue
            federal = {f8959, ctc_all, retirement} & set(row["assumptions"])
            expected = (
                {f8959}
                | (
                    {ctc_all}
                    if row["case_id"].startswith("fed_ctc_omitted_")
                    else set()
                )
                | (
                    {retirement}
                    if row["case_id"].startswith("fed_retirement_active_")
                    else set()
                )
            )
            assert federal == expected, row["case_id"]

    # The agreement on the declared state assumptions is not vacuous: each is
    # on both sides exactly where its condition holds.
    ny_city = "ny.it201.city_resident_tax_not_included"
    ny_414h = "ny.it201.line_21.no_414h_contributions"
    mi_city = "mi.city_income_tax_not_included"
    mi_us_int = "mi.schedule_1.line_10.us_obligation_interest_taxed"
    pa_wages = "pa.pa_40.line_1a.federal_wages"
    declared = {ny_city, ny_414h, mi_city, mi_us_int, pa_wages}
    expected_declared = {
        "ny_omitted": {ny_city, ny_414h},
        "ny_414h_zero": {ny_city},
        "ny_414h_active": {ny_city},
        "ny_mfs_conventions": {ny_city, ny_414h},
        "mi_omitted": {mi_city},
        "mi_interest_zero": {mi_city},
        "mi_interest_active": {mi_city, mi_us_int},
        "pa_wages_omitted": {pa_wages},
        "pa_wages_zero": set(),
        "pa_wages_active": set(),
    }
    for y in (2024, 2025):
        for stem, ids in expected_declared.items():
            for rows in (py_rows, rs_rows):
                row = next(r for r in rows if r["case_id"] == f"{stem}_{y}")
                assert declared & set(row["assumptions"]) == ids, (stem, y)

    # Non-vacuous live planted-fault: removing a shared NY MFS convention from
    # Rust produces an assumption difference.
    mutated_rs = deepcopy(rs_rows)
    mfs_row = next(r for r in mutated_rs if r["case_id"] == "ny_mfs_conventions_2025")
    assert "ny.household_credit.separate_spouse_not_supplied" in mfs_row["assumptions"]
    mfs_row["assumptions"].remove("ny.household_credit.separate_spouse_not_supplied")
    post = compare_shadow_runs(cases, py_rows, mutated_rs)
    post_map = {
        d["case_id"]: (d["python_only"], d["rust_only"])
        for d in post["assumption_diffs"]
    }
    assert post_map
    assert (
        "ny.household_credit.separate_spouse_not_supplied"
        in post_map["ny_mfs_conventions_2025"][0]
    )


def _bound_fact_probe_cases() -> list[dict[str, Any]]:
    """Omitted, explicit-zero and nonzero bound facts, outside the pinned sample."""
    probes = [
        ("ny_bound_omitted", "NY", "Single", {"w2_income": 90_000}, {}),
        (
            "ny_bound_explicit_zero",
            "NY",
            "Single",
            {"w2_income": 90_000, "num_dependents": 0, "schedule_1_income": 0},
            {"ny_it201_Dependents": "0", "ny_it201_Schedule1Income": "0"},
        ),
        (
            "ny_bound_active",
            "NY",
            "Single",
            {"w2_income": 90_000, "num_dependents": 2},
            {"ny_it201_Dependents": "2"},
        ),
        (
            "pa_dividends_lifted",
            "PA",
            "Single",
            {"w2_income": 75_000, "qualified_dividends": 500},
            {
                "pa_40_L1a_gross_compensation": "75000",
                "pa_40_L3_dividend_income": "500",
            },
        ),
        (
            "pa_dividends_explicit_zero",
            "PA",
            "Single",
            {"w2_income": 75_000, "ordinary_dividends": 0},
            {"pa_40_L1a_gross_compensation": "75000", "pa_40_L3_dividend_income": "0"},
        ),
        (
            "az_derived_children_explicit_zero",
            "AZ",
            "Married/Joint",
            {"w2_income": 100_000, "num_dependents": 2, "num_ctc_dependents": 0},
            {"az_140_Dependents": "2"},
        ),
        (
            "oh_filer_65_explicit_false",
            "OH",
            "Single",
            {"w2_income": 80_000, "filer_65_or_older": False},
            {"oh_it1040_Filer65": "0"},
        ),
    ]
    return [
        {
            "case_id": f"{case_id}_{year}",
            "family": "bound_fact_presence",
            "year": year,
            "jurisdiction": jurisdiction,
            "status": status,
            "standard_or_itemized": "Auto",
            "naturals": naturals,
            "state_facts": {},
            "expected_bound_facts": expected,
        }
        for year in (2024, 2025)
        for case_id, jurisdiction, status, naturals, expected in probes
    ]


@pytest.mark.requires_graph
def test_bound_facts_bind_only_supplied_or_nonzero_values() -> None:
    """An omitted bound fact is left to Absence::Zero; an explicit 0 still binds.

    Both preparers write a bound fact when its value is nonzero or the caller
    passed its field. A derived count (AZ under-17 children from
    num_ctc_dependents) is never the caller's own value, so its 0 is not
    written even when the field it derives from is passed.
    """
    cases = _bound_fact_probe_cases()
    py_rows = run_python_shadow(cases)
    rs_rows = run_rust_shadow(cases)
    report = compare_shadow_runs(cases, py_rows, rs_rows)
    assert report["paired_ok"] == len(cases)
    assert report["binding_diffs"] == []
    for case, row in zip(cases, py_rows, strict=True):
        assert row["bound_facts"] == case["expected_bound_facts"], case["case_id"]


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("state", "status", "zeros"),
    [
        ("NY", "Single", {"num_dependents": 0, "schedule_1_income": 0}),
        ("PA", "Single", {"ordinary_dividends": 0, "taxable_interest": 0}),
        ("OH", "Single", {"filer_65_or_older": False, "num_dependents": 0}),
    ],
)
def test_explicit_zero_bound_facts_give_the_omitted_return(
    year: int, state: str, status: str, zeros: dict[str, Any]
) -> None:
    """Writing a bound fact's 0 or leaving it to Absence::Zero gives one return."""
    base = {
        "year": year,
        "state": state,
        "filing_status": status,
        "w2_income": 80_000,
        "backend": "graph",
    }
    omitted = evaluate_return(**base)
    explicit = evaluate_return(**base, **zeros)
    assert explicit.model_dump() == omitted.model_dump()


IN_HOUSING = "in.schedule_2.lines_1_2.housing_deductions_not_claimed"
IN_US_INTEREST = "in.schedule_2.line_4.us_obligation_interest_taxed"


def _indiana_federal_probe_cases() -> list[dict[str, Any]]:
    """Indiana returns whose line conventions read lowered federal nodes."""
    probes = [
        ("in_wages_interest", {"w2_income": 80_000, "taxable_interest": 5_000}),
        ("in_wages_dividends", {"w2_income": 80_000, "qualified_dividends": 3_000}),
        ("in_interest_only", {"taxable_interest": 5_000}),
        ("in_dividends_only", {"qualified_dividends": 3_000}),
    ]
    return [
        {
            "case_id": f"{case_id}_{year}",
            "family": "in_federal_conventions",
            "year": year,
            "jurisdiction": "IN",
            "status": "Single",
            "standard_or_itemized": "Auto",
            "naturals": naturals,
            "state_facts": {"county_code": 29},
        }
        for year in (2024, 2025)
        for case_id, naturals in probes
    ]


@pytest.mark.requires_graph
def test_indiana_conventions_read_lowered_federal_values() -> None:
    """Rust reads interest and normalized dividends on federal nodes, as Python does.

    No rent or property tax is given, so the housing notice applies whenever
    Indiana taxes income; the U.S. obligation notice reads federal line 2b,
    so only taxable interest raises it. Dividends reach Indiana only through
    federal AGI, with ordinary dividends lifted to the qualified amount.
    """
    cases = _indiana_federal_probe_cases()
    py_rows = run_python_shadow(cases)
    rs_rows = run_rust_shadow(cases)
    report = compare_shadow_runs(cases, py_rows, rs_rows)
    assert report["paired_ok"] == len(cases)
    assert report["binding_diffs"] == []
    assert {
        d["case_id"]: (d["python_only"], d["rust_only"])
        for d in report["assumption_diffs"]
    } == {
        f"{case}_{year}": (["federal.form_1040.line_3b.includes_qualified"], [])
        for year in (2024, 2025)
        for case in ("in_wages_dividends", "in_dividends_only")
    }
    f8959 = "federal.form_8959.line_1.w2_box_1_used_as_box_5"
    for case, row in zip(cases, rs_rows, strict=True):
        expected = {IN_HOUSING}
        if "taxable_interest" in case["naturals"]:
            expected.add(IN_US_INTEREST)
        if case["naturals"].get("w2_income"):
            expected.add(f8959)
        assert set(row["assumptions"]) == expected, case["case_id"]


NEGATIVE_INPUT_KINDS = {"validation_error": "unsupported_input"}
"""Python's pydantic refusal and the Rust preparer's refusal of the same input."""


def _negative_input_cases() -> list[dict[str, Any]]:
    """Negative counts and amounts, outside the pinned sample."""
    probes = [
        ("num_dependents", {"num_dependents": -1}),
        ("num_ctc_dependents", {"num_dependents": 1, "num_ctc_dependents": -1}),
        ("num_eitc_children", {"num_eitc_children": -1}),
        ("tax_exempt_interest", {"tax_exempt_interest": -1.0}),
        ("qbi_w2_wages", {"qbi_w2_wages": -1.0}),
        ("state_and_local_taxes", {"state_and_local_taxes": -1.0}),
        ("w2_income", {"w2_income": -1.0}),
    ]
    return [
        {
            "case_id": f"negative_{field}_{jurisdiction}_{year}",
            "family": "negative_inputs",
            "year": year,
            "jurisdiction": jurisdiction,
            "status": "Single",
            "standard_or_itemized": "Auto",
            "naturals": {"w2_income": 50_000} | naturals,
            "state_facts": {},
            "refused_field": field,
        }
        for year in (2024, 2025)
        for jurisdiction in ("US", "NY")
        for field, naturals in probes
    ]


@pytest.mark.requires_graph
def test_both_preparers_refuse_the_same_negative_inputs() -> None:
    """Python and Rust refuse each negative count and nonnegative amount alike.

    Both name the input. Python raises pydantic's ValidationError while it
    validates the public model; the Rust preparer reports unsupported_input
    while it parses the natural. Zero of each is accepted by both.
    """
    cases = _negative_input_cases()
    report = compare_shadow_runs(
        cases, run_python_shadow(cases), run_rust_shadow(cases)
    )
    assert report["outcome_diffs"] == []
    assert report["paired_error"] == len(cases)
    assert {d["case_id"] for d in report["error_diffs"]} == {
        c["case_id"] for c in cases
    }
    for diff, case in zip(report["error_diffs"], cases, strict=True):
        python, rust = diff["python_error"], diff["rust_error"]
        assert python["field"] == rust["field"] == case["refused_field"]
        assert NEGATIVE_INPUT_KINDS[python["kind"]] == rust["kind"]

    zeros = [
        case
        | {
            "case_id": case["case_id"].replace("negative", "zero"),
            "naturals": case["naturals"] | {case["refused_field"]: 0},
        }
        for case in cases
    ]
    report = compare_shadow_runs(
        zeros, run_python_shadow(zeros), run_rust_shadow(zeros)
    )
    assert report["paired_ok"] == len(zeros)
    assert report["binding_diffs"] == []


@pytest.mark.requires_graph
def test_rust_shadow_does_not_yet_repeat_the_special_gain_checks() -> None:
    """Pin a known gap: the private Rust preparer lowers what Python refuses.

    Python refuses special-rate gain above the long-term gain (model
    validation) and beside a short-term loss (special_rate_gain_with_loss).
    The private shadow preparer has neither check and prepares both returns;
    the public paths all run the Python checks first. When the preparer gains
    them, these become refusals on both sides.
    """
    base = {
        "family": "special_gain_checks",
        "jurisdiction": "US",
        "status": "Single",
        "standard_or_itemized": "Auto",
        "state_facts": {},
    }
    cases = []
    for year in (2024, 2025):
        cases.append(
            {
                **base,
                "case_id": f"special_oversum_{year}",
                "year": year,
                "naturals": {
                    "w2_income": 100_000,
                    "long_term_capital_gains": 10_000,
                    "collectibles_gain": 20_000,
                },
            }
        )
        cases.append(
            {
                **base,
                "case_id": f"special_short_term_loss_{year}",
                "year": year,
                "naturals": {
                    "w2_income": 100_000,
                    "short_term_capital_gains": -1_000,
                    "long_term_capital_gains": 20_000,
                    "collectibles_gain": 20_000,
                },
            }
        )
    rs_rows = run_rust_shadow(cases)
    assert {row["case_id"]: row["outcome"] for row in rs_rows} == {
        case["case_id"]: "ok" for case in cases
    }
    py_rows = run_python_shadow(cases)
    assert {row["case_id"]: row["outcome"] for row in py_rows} == {
        case["case_id"]: "error" for case in cases
    }


def _claimable_probe_cases() -> list[dict[str, Any]]:
    """Federal and state returns with the dependent-filer flags, outside the pinned sample."""
    probes = [
        (
            "fed_claimable_active",
            "US",
            "Single",
            {
                "w2_income": 8_000,
                "taxable_interest": 2_000,
                "filer_claimable_as_dependent": True,
            },
        ),
        (
            "fed_claimable_explicit_false",
            "US",
            "Single",
            {"w2_income": 8_000, "filer_claimable_as_dependent": False},
        ),
        (
            "fed_spouse_claimable_joint",
            "US",
            "Married/Joint",
            {"w2_income": 3_000, "spouse_claimable_as_dependent": True},
        ),
        (
            "ma_claimable_active",
            "MA",
            "Single",
            {"w2_income": 8_000, "filer_claimable_as_dependent": True},
        ),
    ]
    return [
        {
            "case_id": f"{case_id}_{year}",
            "family": "claimable_dependent",
            "year": year,
            "jurisdiction": jurisdiction,
            "status": status,
            "standard_or_itemized": "Auto",
            "naturals": naturals,
            "state_facts": {},
        }
        for year in (2024, 2025)
        for case_id, jurisdiction, status, naturals in probes
    ]


@pytest.mark.requires_graph
def test_claimable_flags_lower_to_the_same_federal_nodes() -> None:
    """Rust lowers both dependent-filer flags to the nodes Python sets.

    Each flag is a federal fact bound to its concept, so the manifest lowering
    reaches us_1040_FilerClaimable and us_1040_SpouseClaimable as Python does;
    a False flag sets no node on either side (the node's absence is zero).
    The federal records agree; the state research-gap record is Python's.
    """
    cases = _claimable_probe_cases()
    py_rows = run_python_shadow(cases)
    rs_rows = run_rust_shadow(cases)
    report = compare_shadow_runs(cases, py_rows, rs_rows)
    assert report["paired_ok"] == len(cases)
    assert report["binding_diffs"] == []
    rs_by_id = {row["case_id"]: row for row in rs_rows}
    for year in (2024, 2025):
        active = rs_by_id[f"fed_claimable_active_{year}"]["federal_inputs"]
        explicit = rs_by_id[f"fed_claimable_explicit_false_{year}"]["federal_inputs"]
        joint = rs_by_id[f"fed_spouse_claimable_joint_{year}"]["federal_inputs"]
        assert active["us_1040_FilerClaimable"] == "1"
        assert "us_1040_FilerClaimable" not in explicit
        assert joint["us_1040_SpouseClaimable"] == "1"
    not_researched = "state.claimable_dependent.provision_not_researched"
    observed = {
        d["case_id"]: (d["python_only"], d["rust_only"])
        for d in report["assumption_diffs"]
    }
    # The explicit False probes can claim a childless credit, so Python
    # also asks for eligibility where the native binding has no notice.
    for year in (2024, 2025):
        assert observed.pop(f"fed_claimable_explicit_false_{year}") == (
            ["federal.schedule_eic.undetermined"],
            [],
        )
    assert {case_id for case_id in observed} == {
        case["case_id"] for case in cases if case["jurisdiction"] == "MA"
    }
    for python_only, rust_only in observed.values():
        assert rust_only == []
        assert not_researched in python_only


def _claimable_gap_case(
    case_id: str, status: str, naturals: dict[str, Any]
) -> dict[str, Any]:
    return {
        "case_id": case_id,
        "family": "claimable_dependent",
        "year": 2025,
        "jurisdiction": "US",
        "status": status,
        "standard_or_itemized": "Auto",
        "naturals": naturals,
        "state_facts": {},
    }


@pytest.mark.requires_graph
def test_claimable_refusals_and_records_are_python_only_in_the_shadow() -> None:
    """Pin what the Rust shadow preparer does not yet reproduce for the flags.

    Python refuses a claimable return with dependents, the spouse flag off a
    joint return, the filer flag on Widow(er) and eitc_eligible=True with no
    EIC child; the manifest declares no such conditional invariant (the Rust
    exact solver refuses all four, the
    shadow preparer does not, as for spouse_blind on a Single return). The
    Form 8615 and joint-return-with-tax records are Python's: the first sums
    exact decimals and branches by year and age box, the second reads the
    computed tax, and neither is a manifest reported_when condition. This
    test fails when the shadow learns either, so the pin can move
    (tenforty-9dy0).
    """
    claimable = {"filer_claimable_as_dependent": True}
    refused = [
        _claimable_gap_case(
            "with_dependents",
            "Single",
            {"w2_income": 8_000, "num_dependents": 1, **claimable},
        ),
        _claimable_gap_case(
            "spouse_flag_separate",
            "Married/Sep",
            {"w2_income": 8_000, "spouse_claimable_as_dependent": True},
        ),
        _claimable_gap_case(
            "qualifying_surviving_spouse",
            "Widow(er)",
            {"w2_income": 8_000, **claimable},
        ),
        _claimable_gap_case(
            "eic_eligible_without_child",
            "Single",
            {
                "w2_income": 8_000,
                "eitc_eligible": True,
                "num_eitc_children": 0,
                **claimable,
            },
        ),
    ]
    recorded = [
        _claimable_gap_case(
            "form_8615",
            "Single",
            {"w2_income": 1_000, "taxable_interest": 5_000, **claimable},
        ),
        _claimable_gap_case(
            "joint_with_tax",
            "Married/Joint",
            {"w2_income": 60_000, "spouse_claimable_as_dependent": True},
        ),
    ]
    cases = refused + recorded
    py_rows = run_python_shadow(cases)
    rs_rows = run_rust_shadow(cases)
    report = compare_shadow_runs(cases, py_rows, rs_rows)
    assert report["paired_ok"] == len(recorded)
    assert sorted(d["case_id"] for d in report["outcome_diffs"]) == sorted(
        case["case_id"] for case in refused
    )
    for diff in report["outcome_diffs"]:
        assert diff["python"]["error"]["kind"] == "validation_error"
        assert diff["rust"]["outcome"] == "ok"
    assert {
        d["case_id"]: (d["python_only"], d["rust_only"])
        for d in report["assumption_diffs"]
    } == {
        "form_8615": (["federal.form_8615.not_applied"], []),
        "joint_with_tax": (["federal.dependent_filer.joint_return_with_tax"], []),
    }

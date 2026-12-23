"""Reusable cross-client differential comparator for Python graph vs packed Node WASM.

Test-only baseline for tenforty-6j67.1. Compares the installed Python graph
backend against an offline-installed packed ``@mmacpherson/tenforty`` Node
tarball on matching graph/manifest bytes. Neither engine establishes expected
tax law; this harness measures cross-client consistency only.
"""

from __future__ import annotations

import hashlib
import json
import math
import shutil
import subprocess
from copy import deepcopy
from pathlib import Path
from typing import Any

import pytest

import tenforty
from tenforty import UnsupportedInputError, evaluate_return, state_facts
from tenforty.graph_scope import GRAPH_SCOPE_YEARS, IN_SCOPE, NO_INCOME_TAX_STATES
from tenforty.models import OTSState
from tenforty.state_facts import (
    CTC_QUALIFYING_CHILDREN_ID,
    FEDERAL_MEDICARE_WAGES_ID,
)

STATUS_CROSSWALK: dict[str, str] = {
    "single": "Single",
    "married_joint": "Married/Joint",
    "married_separate": "Married/Sep",
    "head_of_household": "Head_of_House",
    "qualifying_widow": "Widow(er)",
}

COMMON_MONETARY_FIELDS: tuple[str, ...] = (
    "federal_adjusted_gross_income",
    "federal_taxable_income",
    "federal_qbi_deduction",
    "federal_amt",
    "federal_se_tax",
    "federal_niit",
    "federal_additional_medicare_tax",
    "federal_total_tax",
    "state_adjusted_gross_income",
    "state_taxable_income",
    "state_total_tax",
    "total_tax",
)

AGI_RATE_FIELDS: tuple[tuple[str, str], ...] = (
    ("federal_total_tax", "federal_tax_percent_of_federal_agi"),
    ("state_total_tax", "state_tax_percent_of_federal_agi"),
    ("total_tax", "total_tax_percent_of_federal_agi"),
)

REQUIRED_ARTIFACT_FILES: tuple[str, ...] = (
    "us_tax_graph_2024.json",
    "us_tax_graph_2024.manifest.json",
    "us_tax_graph_2025.json",
    "us_tax_graph_2025.manifest.json",
)


class ComparatorError(AssertionError):
    """Raised when structural comparison invariants fail (dropped/dup rows, artifact drift)."""


def installed_python_forms_dir() -> Path:
    """Return the forms directory from the installed ``tenforty`` package."""
    return Path(tenforty.__file__).resolve().parent / "forms"


def sha256_file(path: Path) -> str:
    """Return lowercase hex SHA-256 digest of a file."""
    return hashlib.sha256(path.read_bytes()).hexdigest()


def collect_artifact_hashes(forms_dir: Path) -> dict[str, str]:
    """Hash all required graph and manifest JSON files in ``forms_dir``."""
    hashes: dict[str, str] = {}
    for filename in REQUIRED_ARTIFACT_FILES:
        file_path = forms_dir / filename
        if not file_path.is_file():
            raise ComparatorError(f"Missing required graph artifact: {file_path}")
        hashes[filename] = sha256_file(file_path)
    return hashes


def verify_artifact_hashes(
    py_hashes: dict[str, str],
    js_hashes: dict[str, str],
) -> None:
    """Fail closed if Python and packed Node graph/manifest bytes differ."""
    if set(py_hashes) != set(js_hashes):
        raise ComparatorError(
            f"Artifact file set mismatch: py={sorted(py_hashes)} js={sorted(js_hashes)}"
        )
    mismatches = {
        name: {"python": py_hashes[name], "node": js_hashes[name]}
        for name in sorted(py_hashes)
        if py_hashes[name] != js_hashes[name]
    }
    if mismatches:
        raise ComparatorError(f"Graph/manifest artifact SHA-256 mismatch: {mismatches}")


def pack_and_install_node_consumer(
    worktree_root: Path,
    consumer_dir: Path,
) -> tuple[Path, dict[str, Any]]:
    """Pack ``bindings/wasm/js`` and install offline into ``consumer_dir``."""
    pkg_dir = worktree_root / "bindings" / "wasm" / "js"
    if not (pkg_dir / "dist" / "node.js").is_file():
        raise ComparatorError(
            f"Staged npm package not found at {pkg_dir / 'dist'}; run npm run build first"
        )
    consumer_dir.mkdir(parents=True, exist_ok=True)
    pack_raw = subprocess.check_output(
        [
            "npm",
            "pack",
            "--ignore-scripts",
            "--json",
            "--pack-destination",
            str(consumer_dir),
        ],
        cwd=pkg_dir,
        text=True,
    )
    parsed_pack = json.loads(pack_raw)
    pack_info = (
        parsed_pack[0]
        if isinstance(parsed_pack, list)
        else next(iter(parsed_pack.values()))
    )
    tarball = consumer_dir / pack_info["filename"]
    (consumer_dir / "package.json").write_text(
        json.dumps({"private": True, "type": "module"}) + "\n",
        encoding="utf-8",
    )
    subprocess.run(
        [
            "npm",
            "install",
            "--offline",
            "--ignore-scripts",
            "--no-audit",
            "--no-fund",
            str(tarball),
        ],
        cwd=consumer_dir,
        check=True,
        capture_output=True,
        text=True,
    )
    installed_pkg = consumer_dir / "node_modules" / "@mmacpherson" / "tenforty"
    return installed_pkg, {
        "filename": pack_info["filename"],
        "size": pack_info["size"],
        "unpackedSize": pack_info["unpackedSize"],
        "integrity": pack_info["integrity"],
        "tarball_sha256": sha256_file(tarball),
    }


def query_node_coverage(consumer_dir: Path) -> dict[int, dict[str, Any]]:
    """Call ``getCoverage(year)`` from the offline-installed packed Node package."""
    script = (
        'import { getCoverage } from "@mmacpherson/tenforty";\n'
        "const out = {};\n"
        "for (const y of [2024, 2025]) out[y] = getCoverage(y);\n"
        "console.log(JSON.stringify(out));\n"
    )
    raw = subprocess.check_output(
        ["node", "--input-type=module", "-e", script],
        cwd=consumer_dir,
        text=True,
    )
    parsed = json.loads(raw)
    return {int(year): info for year, info in parsed.items()}


def compare_coverage(node_coverage: dict[int, dict[str, Any]]) -> dict[str, Any]:
    """Compare supported (year, jurisdiction, status) coverage in both directions."""
    py_pairs: set[tuple[int, str, str]] = set()
    for year in GRAPH_SCOPE_YEARS:
        for js_status in STATUS_CROSSWALK:
            py_pairs.add((year, "US", js_status))
        for state, scope_year in IN_SCOPE:
            if scope_year == year:
                for js_status in STATUS_CROSSWALK:
                    py_pairs.add((year, state.value, js_status))

    js_pairs: set[tuple[int, str, str]] = set()
    for year, info in node_coverage.items():
        for jurisdiction, statuses in info["jurisdictions"].items():
            for js_status in statuses:
                if js_status not in STATUS_CROSSWALK:
                    raise ComparatorError(f"Unmapped JS filing status: {js_status!r}")
                js_pairs.add((year, jurisdiction, js_status))

    excluded_jurisdictions = sorted(
        {
            state.value
            for state in OTSState
            if state != OTSState.NONE
            and state not in NO_INCOME_TAX_STATES
            and not any((state, year) in IN_SCOPE for year in GRAPH_SCOPE_YEARS)
        }
    )

    intersection = sorted(py_pairs & js_pairs)
    py_only = sorted(py_pairs - js_pairs)
    js_only = sorted(js_pairs - py_pairs)
    return {
        "python_in_scope_combinations": len(py_pairs),
        "node_advertised_combinations": len(js_pairs),
        "intersection_combinations": len(intersection),
        "python_only_combinations": len(py_only),
        "node_only_combinations": len(js_only),
        "python_only_list": [
            {"year": y, "jurisdiction": j, "filing_status": s} for y, j, s in py_only
        ],
        "node_only_list": [
            {"year": y, "jurisdiction": j, "filing_status": s} for y, j, s in js_only
        ],
        "excluded_jurisdictions": excluded_jurisdictions,
    }


def build_case_matrix(node_coverage: dict[int, dict[str, Any]]) -> list[dict[str, Any]]:
    """Build deterministic synthetic case matrix from coverage declarations."""
    cases: list[dict[str, Any]] = []
    seen_ids: set[str] = set()

    def add_case(
        case_id: str,
        category: str,
        year: int,
        jurisdiction: str,
        js_status: str,
        inputs: dict[str, Any],
        *,
        expected_outcome: str = "ok",
        expected_refusal_kind: str | None = None,
        expected_refusal_evidence: dict[str, list[str]] | None = None,
    ) -> None:
        if case_id in seen_ids:
            raise ComparatorError(f"Duplicate generated case_id: {case_id}")
        seen_ids.add(case_id)
        cases.append(
            {
                "case_id": case_id,
                "category": category,
                "year": year,
                "jurisdiction": jurisdiction,
                "js_status": js_status,
                "py_status": STATUS_CROSSWALK[js_status],
                "inputs": inputs,
                "expected_outcome": expected_outcome,
                "expected_refusal_kind": expected_refusal_kind,
                "expected_refusal_evidence": expected_refusal_evidence,
            }
        )

    # 1. Full supported intersection at $90,000 synthetic wages
    for year in sorted(node_coverage):
        for jurisdiction in sorted(node_coverage[year]["jurisdictions"]):
            for js_status in node_coverage[year]["jurisdictions"][jurisdiction]:
                add_case(
                    f"cov_{year}_{jurisdiction}_{js_status}_90k",
                    "coverage_intersection",
                    year,
                    jurisdiction,
                    js_status,
                    {"w2_income": 90_000},
                )

    # 2. Zero-wage vs positive-wage Form 8959 disclosure probes (2024 & 2025)
    for year in (2024, 2025):
        for jurisdiction in ("US", "CA", "NY", "MI", "OH", "WA"):
            add_case(
                f"w2zero_{year}_{jurisdiction}_single",
                "zero_vs_positive_wages",
                year,
                jurisdiction,
                "single",
                {"w2_income": 0, "taxable_interest": 20_000},
            )
            add_case(
                f"w2one_{year}_{jurisdiction}_single",
                "zero_vs_positive_wages",
                year,
                jurisdiction,
                "single",
                {"w2_income": 1, "taxable_interest": 20_000},
            )

    # 3. Hand-checkable WA capital gains excise disclosure boundary
    for year in (2024, 2025):
        add_case(
            f"wa_ltcg_high_{year}",
            "wa_capital_gains_disclosure",
            year,
            "WA",
            "single",
            {"w2_income": 60_000, "long_term_capital_gains": 1_500_000},
        )
        add_case(
            f"wa_ltcg_zero_{year}",
            "wa_capital_gains_disclosure",
            year,
            "WA",
            "single",
            {"w2_income": 60_000, "long_term_capital_gains": 0},
        )

    # 4. Explicit zero vs nonzero triggers & deduction elections
    for year in (2024, 2025):
        add_case(
            f"ca_sch1_zero_{year}",
            "explicit_zero_vs_nonzero",
            year,
            "CA",
            "single",
            {"w2_income": 60_000, "schedule_1_income": 0},
        )
        add_case(
            f"ca_sch1_pos_{year}",
            "refusal_required_fact",
            year,
            "CA",
            "single",
            {"w2_income": 60_000, "schedule_1_income": 500},
            expected_outcome="error",
            expected_refusal_kind="required_fact",
            expected_refusal_evidence={
                "python_tokens": ["taxable_other_income"],
                "node_tokens": ["state_facts.CA.taxable_other_income"],
            },
        )
        add_case(
            f"ca_iso_pos_{year}",
            "refusal_required_fact",
            year,
            "CA",
            "single",
            {"w2_income": 150_000, "incentive_stock_option_gains": 100_000},
            expected_outcome="error",
            expected_refusal_kind="required_fact",
            expected_refusal_evidence={
                "python_tokens": ["alternative_minimum_tax"],
                "node_tokens": ["state_facts.CA.alternative_minimum_tax"],
            },
        )
        add_case(
            f"va_itemized_auto_{year}",
            "refusal_required_fact",
            year,
            "VA",
            "single",
            {
                "w2_income": 80_000,
                "itemized_deductions": 20_000,
                "standard_or_itemized": "Auto",
            },
            expected_outcome="error",
            expected_refusal_kind="required_fact",
            expected_refusal_evidence={
                "python_tokens": ["itemized_deductions"],
                "node_tokens": ["state_facts.VA.itemized_deductions"],
            },
        )
        add_case(
            f"va_itemized_std_{year}",
            "explicit_zero_vs_nonzero",
            year,
            "VA",
            "single",
            {
                "w2_income": 80_000,
                "itemized_deductions": 20_000,
                "standard_or_itemized": "Standard",
            },
        )

    # 5. Status-required-fact refusals (OH/VA/MS MFJ, NC MFS, IN county)
    for year in (2024, 2025):
        for state, js_status, label, py_tokens, node_tokens in (
            (
                "OH",
                "married_joint",
                "oh_mfj_missing_fact",
                ["spouses_both_have_qualifying_income"],
                ["Ohio", "need information this calculator doesn't collect yet"],
            ),
            (
                "VA",
                "married_joint",
                "va_mfj_missing_fact",
                ["spouse"],
                ["Virginia", "need information this calculator doesn't collect yet"],
            ),
            (
                "MS",
                "married_joint",
                "ms_mfj_missing_fact",
                ["spouse"],
                ["Mississippi", "need information this calculator doesn't collect yet"],
            ),
            (
                "NC",
                "married_separate",
                "nc_mfs_missing_fact",
                ["spouse"],
                [
                    "North Carolina",
                    "need information this calculator doesn't collect yet",
                ],
            ),
            (
                "IN",
                "single",
                "in_single_missing_county",
                ["county_code"],
                ["Indiana", "need information this calculator doesn't collect yet"],
            ),
        ):
            add_case(
                f"refuse_{label}_{year}",
                "refusal_required_fact",
                year,
                state,
                js_status,
                {"w2_income": 100_000},
                expected_outcome="error",
                expected_refusal_kind="required_fact",
                expected_refusal_evidence={
                    "python_tokens": py_tokens,
                    "node_tokens": node_tokens,
                },
            )

    # 6. Excluded / unvalidated jurisdiction refusals
    for year in (2024, 2025):
        for state in ("DC", "MD", "CT"):
            add_case(
                f"excluded_{state}_{year}_single",
                "refusal_excluded_jurisdiction",
                year,
                state,
                "single",
                {"w2_income": 60_000},
                expected_outcome="error",
                expected_refusal_kind="excluded_jurisdiction",
                expected_refusal_evidence={
                    "python_tokens": [state, str(year)],
                    "node_tokens": [state, str(year)],
                },
            )

    return cases


def _py_agi_rate(tax: float | None, agi: float | None) -> float | None:
    if tax is None or agi is None or agi <= 0:
        return None
    return tax / agi * 100.0


def _is_valid_finite_number(value: Any) -> bool:
    return (
        isinstance(value, (int, float))
        and not isinstance(value, bool)
        and math.isfinite(float(value))
    )


def run_python_cases(cases: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Run all synthetic cases through installed Python ``evaluate_return`` (graph)."""
    results: list[dict[str, Any]] = []
    for case in cases:
        kwargs: dict[str, Any] = {
            "year": case["year"],
            "state": None if case["jurisdiction"] == "US" else case["jurisdiction"],
            "filing_status": case["py_status"],
            "backend": "graph",
            **case["inputs"],
        }
        try:
            res = evaluate_return(**kwargs)
            dumped = res.model_dump()
            missing_fields: list[str] = []
            malformed_fields: list[dict[str, Any]] = []
            monetary: dict[str, float | None] = {}
            for k in COMMON_MONETARY_FIELDS:
                if k not in dumped:
                    missing_fields.append(k)
                    continue
                val = dumped[k]
                if val is not None and not _is_valid_finite_number(val):
                    malformed_fields.append(
                        {"field": k, "value": repr(val), "type": type(val).__name__}
                    )
                else:
                    monetary[k] = val

            agi = monetary.get("federal_adjusted_gross_income")
            rates: dict[str, float | None] = {}
            for tax_field, js_key in AGI_RATE_FIELDS:
                rate = _py_agi_rate(monetary.get(tax_field), agi)
                if rate is not None and not _is_valid_finite_number(rate):
                    malformed_fields.append(
                        {
                            "field": js_key,
                            "value": repr(rate),
                            "type": type(rate).__name__,
                        }
                    )
                else:
                    rates[js_key] = rate

            assumptions: list[str] = []
            if not hasattr(res, "assumptions") or res.assumptions is None:
                missing_fields.append("assumptions")
            elif not isinstance(res.assumptions, (list, tuple)):
                malformed_fields.append(
                    {
                        "field": "assumptions",
                        "value": repr(res.assumptions),
                        "type": type(res.assumptions).__name__,
                    }
                )
            else:
                for item in res.assumptions:
                    aid = getattr(item, "id", None)
                    if not isinstance(aid, str) or not aid:
                        malformed_fields.append(
                            {
                                "field": "assumptions",
                                "value": repr(item),
                                "type": type(item).__name__,
                            }
                        )
                    else:
                        assumptions.append(aid)
                assumptions.sort()

            results.append(
                {
                    "case_id": case["case_id"],
                    "outcome": "ok",
                    "monetary": monetary,
                    "agi_rates": rates,
                    "assumptions": assumptions,
                    "missing_fields": missing_fields,
                    "malformed_fields": malformed_fields,
                }
            )
        except Exception as exc:
            results.append(
                {
                    "case_id": case["case_id"],
                    "outcome": "error",
                    "error_type": type(exc).__name__,
                    "error_code": getattr(exc, "code", None),
                    "error_message": str(exc),
                }
            )
    return results


def run_node_cases(
    consumer_dir: Path,
    cases: list[dict[str, Any]],
) -> list[dict[str, Any]]:
    """Run all synthetic cases through the offline-installed packed Node package."""
    runner_js = consumer_dir / "_baseline_runner.mjs"
    cases_json = consumer_dir / "_baseline_cases.json"
    cases_json.write_text(json.dumps(cases), encoding="utf-8")
    runner_js.write_text(
        """import { readFileSync } from "node:fs";
import { evaluateReturn } from "@mmacpherson/tenforty";

const MONETARY = [
  "federal_adjusted_gross_income",
  "federal_taxable_income",
  "federal_qbi_deduction",
  "federal_amt",
  "federal_se_tax",
  "federal_niit",
  "federal_additional_medicare_tax",
  "federal_total_tax",
  "state_adjusted_gross_income",
  "state_taxable_income",
  "state_total_tax",
  "total_tax",
];
const AGI_RATES = [
  "federal_tax_percent_of_federal_agi",
  "state_tax_percent_of_federal_agi",
  "total_tax_percent_of_federal_agi",
];

function extractNumericMap(res, keys, missing, malformed) {
  const out = {};
  for (const k of keys) {
    if (!Object.prototype.hasOwnProperty.call(res, k) || res[k] === undefined) {
      missing.push(k);
      continue;
    }
    const v = res[k];
    if (v === null) {
      out[k] = null;
    } else if (typeof v !== "number" || !Number.isFinite(v)) {
      malformed.push({ field: k, value: String(v), type: typeof v });
    } else {
      out[k] = v;
    }
  }
  return out;
}

const cases = JSON.parse(readFileSync("_baseline_cases.json", "utf8"));
const results = [];
for (const c of cases) {
  const req = {
    year: c.year,
    state: c.jurisdiction,
    filing_status: c.js_status,
    ...c.inputs,
  };
  try {
    const res = await evaluateReturn(req);
    const missing_fields = [];
    const malformed_fields = [];
    const monetary = extractNumericMap(res, MONETARY, missing_fields, malformed_fields);
    const agi_rates = extractNumericMap(res, AGI_RATES, missing_fields, malformed_fields);

    let assumptions = [];
    if (!Object.prototype.hasOwnProperty.call(res, "assumptions") || res.assumptions === undefined) {
      missing_fields.push("assumptions");
    } else if (!Array.isArray(res.assumptions)) {
      malformed_fields.push({
        field: "assumptions",
        value: String(res.assumptions),
        type: typeof res.assumptions,
      });
    } else {
      for (const a of res.assumptions) {
        if (!a || typeof a.id !== "string" || a.id.length === 0) {
          malformed_fields.push({
            field: "assumptions",
            value: String(a),
            type: typeof a,
          });
        } else {
          assumptions.push(a.id);
        }
      }
      assumptions.sort();
    }

    results.push({
      case_id: c.case_id,
      outcome: "ok",
      monetary,
      agi_rates,
      assumptions,
      missing_fields,
      malformed_fields,
    });
  } catch (err) {
    results.push({
      case_id: c.case_id,
      outcome: "error",
      error_type: err?.name ?? "Error",
      error_code: err?.code ?? null,
      error_message: String(err?.message ?? err),
    });
  }
}
console.log(JSON.stringify(results));
""",
        encoding="utf-8",
    )
    raw = subprocess.check_output(
        ["node", str(runner_js)],
        cwd=consumer_dir,
        text=True,
    )
    return json.loads(raw)


def _index_unique(side: str, rows: list[dict[str, Any]]) -> dict[str, dict[str, Any]]:
    indexed: dict[str, dict[str, Any]] = {}
    for row in rows:
        cid = row.get("case_id")
        if not isinstance(cid, str):
            raise ComparatorError(f"{side} row missing string case_id: {row!r}")
        if cid in indexed:
            raise ComparatorError(f"Duplicate {side} case_id: {cid}")
        indexed[cid] = row
    return indexed


def _normalize_refusal_kind(side: str, row: dict[str, Any]) -> str:
    """Map client-specific error payloads onto normalized refusal kinds."""
    err_type = row.get("error_type")
    err_code = row.get("error_code")
    if side == "python":
        if err_type == "UnsupportedInputError" and err_code == "required_fact":
            return "required_fact"
        if err_type == "UnsupportedReturnError":
            return "excluded_jurisdiction"
        return "unexpected_error"
    if err_type == "BrowserContractError":
        return "required_fact"
    if err_type == "UnvalidatedJurisdictionError":
        return "excluded_jurisdiction"
    return "unexpected_error"


def _has_refusal_evidence(
    row: dict[str, Any],
    tokens: list[str] | None,
) -> bool:
    if not tokens:
        return True
    message = row.get("error_message")
    if not isinstance(message, str):
        return False
    return all(tok in message for tok in tokens)


def _validate_ok_row_schema(side: str, cid: str, row: dict[str, Any]) -> None:
    """Fail closed if an ok row has absent required keys or non-finite/malformed values."""
    missing = row.get("missing_fields")
    if missing:
        raise ComparatorError(f"{side} row {cid} missing required key(s): {missing!r}")
    malformed = row.get("malformed_fields")
    if malformed:
        raise ComparatorError(
            f"{side} row {cid} has malformed/non-finite value(s): {malformed!r}"
        )
    monetary = row.get("monetary")
    if not isinstance(monetary, dict):
        raise ComparatorError(f"{side} row {cid} missing required key 'monetary'")
    for field in COMMON_MONETARY_FIELDS:
        if field not in monetary:
            raise ComparatorError(
                f"{side} row {cid} missing required monetary key {field!r}"
            )
        val = monetary[field]
        if val is not None and not _is_valid_finite_number(val):
            raise ComparatorError(
                f"{side} row {cid} malformed/non-finite monetary {field!r}: {val!r}"
            )

    agi_rates = row.get("agi_rates")
    if not isinstance(agi_rates, dict):
        raise ComparatorError(f"{side} row {cid} missing required key 'agi_rates'")
    for _, rate_key in AGI_RATE_FIELDS:
        if rate_key not in agi_rates:
            raise ComparatorError(
                f"{side} row {cid} missing required rate key {rate_key!r}"
            )
        val = agi_rates[rate_key]
        if val is not None and not _is_valid_finite_number(val):
            raise ComparatorError(
                f"{side} row {cid} malformed/non-finite rate {rate_key!r}: {val!r}"
            )

    if "assumptions" not in row:
        raise ComparatorError(f"{side} row {cid} missing required key 'assumptions'")
    assumptions = row["assumptions"]
    if not isinstance(assumptions, list) or any(
        not isinstance(aid, str) or not aid for aid in assumptions
    ):
        raise ComparatorError(
            f"{side} row {cid} malformed assumptions list: {assumptions!r}"
        )


def compare_runs(
    cases: list[dict[str, Any]],
    py_rows: list[dict[str, Any]],
    js_rows: list[dict[str, Any]],
    py_artifacts: dict[str, str],
    js_artifacts: dict[str, str],
    *,
    numeric_tol: float = 1e-6,
) -> dict[str, Any]:
    """Compare Python and packed Node results, failing closed on structural loss."""
    verify_artifact_hashes(py_artifacts, js_artifacts)

    expected_ids = [c["case_id"] for c in cases]
    if len(expected_ids) != len(set(expected_ids)):
        raise ComparatorError("Duplicate case_id in input case matrix")
    expected_set = set(expected_ids)

    py_by_id = _index_unique("python", py_rows)
    js_by_id = _index_unique("node", js_rows)

    for side, found in (("python", set(py_by_id)), ("node", set(js_by_id))):
        missing = sorted(expected_set - found)
        extra = sorted(found - expected_set)
        if missing:
            raise ComparatorError(
                f"Dropped {len(missing)} {side} row(s): {missing[:5]}"
            )
        if extra:
            raise ComparatorError(f"Unexpected {side} row(s): {extra[:5]}")

    outcome_mismatches: list[dict[str, Any]] = []
    numeric_mismatches: list[dict[str, Any]] = []
    zero_vs_null_diffs: list[dict[str, Any]] = []
    rate_mismatches: list[dict[str, Any]] = []
    assumption_mismatches: list[dict[str, Any]] = []
    both_ok = 0
    both_error = 0

    for case in cases:
        cid = case["case_id"]
        py = py_by_id[cid]
        js = js_by_id[cid]
        expected_outcome = case.get(
            "expected_outcome",
            "error" if case["category"].startswith("refusal") else "ok",
        )
        expected_refusal_kind = case.get("expected_refusal_kind")
        evidence = case.get("expected_refusal_evidence") or {}

        if py["outcome"] != js["outcome"]:
            outcome_mismatches.append(
                {
                    "case_id": cid,
                    "category": case["category"],
                    "year": case["year"],
                    "jurisdiction": case["jurisdiction"],
                    "status": case["js_status"],
                    "reason": "client_outcome_mismatch",
                    "expected_outcome": expected_outcome,
                    "python": py,
                    "node": js,
                }
            )
            continue

        if py["outcome"] != expected_outcome:
            reason = (
                "both_ok_on_expected_refusal"
                if expected_outcome == "error"
                else "both_error_on_expected_ok"
            )
            outcome_mismatches.append(
                {
                    "case_id": cid,
                    "category": case["category"],
                    "year": case["year"],
                    "jurisdiction": case["jurisdiction"],
                    "status": case["js_status"],
                    "reason": reason,
                    "expected_outcome": expected_outcome,
                    "python": py,
                    "node": js,
                }
            )
            continue

        if py["outcome"] == "error":
            py_kind = _normalize_refusal_kind("python", py)
            js_kind = _normalize_refusal_kind("node", js)
            py_ev_ok = _has_refusal_evidence(py, evidence.get("python_tokens"))
            js_ev_ok = _has_refusal_evidence(js, evidence.get("node_tokens"))
            if (
                py_kind == "unexpected_error"
                or js_kind == "unexpected_error"
                or py_kind != js_kind
                or (
                    expected_refusal_kind is not None
                    and py_kind != expected_refusal_kind
                )
                or not py_ev_ok
                or not js_ev_ok
            ):
                outcome_mismatches.append(
                    {
                        "case_id": cid,
                        "category": case["category"],
                        "year": case["year"],
                        "jurisdiction": case["jurisdiction"],
                        "status": case["js_status"],
                        "reason": "refusal_kind_or_evidence_mismatch",
                        "expected_refusal_kind": expected_refusal_kind,
                        "python_refusal_kind": py_kind,
                        "node_refusal_kind": js_kind,
                        "python_evidence_matched": py_ev_ok,
                        "node_evidence_matched": js_ev_ok,
                        "python": py,
                        "node": js,
                    }
                )
                continue
            both_error += 1
            continue

        _validate_ok_row_schema("python", cid, py)
        _validate_ok_row_schema("node", cid, js)
        both_ok += 1

        # Monetary fields: separate numeric diffs from zero-vs-null representation diffs
        for field in COMMON_MONETARY_FIELDS:
            pv = py["monetary"][field]
            jv = js["monetary"][field]
            if pv is None and jv is None:
                continue
            if (pv is None and jv == 0) or (jv is None and pv == 0):
                zero_vs_null_diffs.append(
                    {
                        "case_id": cid,
                        "category": case["category"],
                        "year": case["year"],
                        "jurisdiction": case["jurisdiction"],
                        "status": case["js_status"],
                        "field": field,
                        "python": pv,
                        "node": jv,
                    }
                )
                continue
            if (
                pv is None
                or jv is None
                or not math.isclose(
                    float(pv), float(jv), rel_tol=0.0, abs_tol=numeric_tol
                )
            ):
                numeric_mismatches.append(
                    {
                        "case_id": cid,
                        "category": case["category"],
                        "year": case["year"],
                        "jurisdiction": case["jurisdiction"],
                        "status": case["js_status"],
                        "field": field,
                        "python": pv,
                        "node": jv,
                    }
                )

        # Matched-denominator AGI percentages
        for _, rate_key in AGI_RATE_FIELDS:
            pr = py["agi_rates"][rate_key]
            jr = js["agi_rates"][rate_key]
            if pr is None and jr is None:
                continue
            if (pr is None and jr == 0) or (jr is None and pr == 0):
                zero_vs_null_diffs.append(
                    {
                        "case_id": cid,
                        "category": case["category"],
                        "year": case["year"],
                        "jurisdiction": case["jurisdiction"],
                        "status": case["js_status"],
                        "field": rate_key,
                        "python": pr,
                        "node": jr,
                    }
                )
                continue
            if (
                pr is None
                or jr is None
                or not math.isclose(float(pr), float(jr), rel_tol=0.0, abs_tol=1e-4)
            ):
                rate_mismatches.append(
                    {
                        "case_id": cid,
                        "category": case["category"],
                        "year": case["year"],
                        "jurisdiction": case["jurisdiction"],
                        "status": case["js_status"],
                        "field": rate_key,
                        "python": pr,
                        "node": jr,
                    }
                )

        # Full assumption ID sets
        py_set = set(py["assumptions"])
        js_set = set(js["assumptions"])
        if py_set != js_set:
            assumption_mismatches.append(
                {
                    "case_id": cid,
                    "category": case["category"],
                    "year": case["year"],
                    "jurisdiction": case["jurisdiction"],
                    "status": case["js_status"],
                    "python_only": sorted(py_set - js_set),
                    "node_only": sorted(js_set - py_set),
                    "python_assumptions": sorted(py_set),
                    "node_assumptions": sorted(js_set),
                }
            )

    return {
        "counts": {
            "total_cases": len(cases),
            "both_ok": both_ok,
            "both_error": both_error,
            "outcome_mismatches": len(outcome_mismatches),
            "numeric_mismatches": len(numeric_mismatches),
            "zero_vs_null_diffs": len(zero_vs_null_diffs),
            "rate_mismatches": len(rate_mismatches),
            "assumption_mismatches": len(assumption_mismatches),
        },
        "outcome_mismatches": outcome_mismatches,
        "numeric_mismatches": numeric_mismatches,
        "zero_vs_null_diffs": zero_vs_null_diffs,
        "rate_mismatches": rate_mismatches,
        "assumption_mismatches": assumption_mismatches,
    }


def node_and_npm_available(worktree_root: Path) -> bool:
    """Return True iff node, npm, and staged bindings/wasm/js/dist are present."""
    return (
        shutil.which("node") is not None
        and shutil.which("npm") is not None
        and (worktree_root / "bindings" / "wasm" / "js" / "dist" / "node.js").is_file()
    )


ROOT = Path(__file__).resolve().parent.parent


def _synthetic_pair() -> tuple[
    list[dict], list[dict], list[dict], dict[str, str], dict[str, str]
]:
    cases = [
        {
            "case_id": "ny_2025_single_90k",
            "category": "synthetic",
            "year": 2025,
            "jurisdiction": "NY",
            "js_status": "single",
            "py_status": "Single",
            "inputs": {"w2_income": 90_000},
        },
        {
            "case_id": "us_2025_single_0",
            "category": "synthetic",
            "year": 2025,
            "jurisdiction": "US",
            "js_status": "single",
            "py_status": "Single",
            "inputs": {"w2_income": 0},
        },
    ]
    monetary_ny = {
        "federal_adjusted_gross_income": 90_000.0,
        "federal_taxable_income": 74_250.0,
        "federal_qbi_deduction": 0.0,
        "federal_amt": 0.0,
        "federal_se_tax": 0.0,
        "federal_niit": 0.0,
        "federal_additional_medicare_tax": 0.0,
        "federal_total_tax": 11_255.0,
        "state_adjusted_gross_income": 90_000.0,
        "state_taxable_income": 82_000.0,
        "state_total_tax": 4_400.0,
        "total_tax": 15_655.0,
    }
    monetary_zero = {k: 0.0 for k in monetary_ny}
    monetary_zero["state_adjusted_gross_income"] = None
    monetary_zero["state_taxable_income"] = None
    rates_ny = {
        "federal_tax_percent_of_federal_agi": 11_255.0 / 90_000.0 * 100.0,
        "state_tax_percent_of_federal_agi": 4_400.0 / 90_000.0 * 100.0,
        "total_tax_percent_of_federal_agi": 15_655.0 / 90_000.0 * 100.0,
    }
    rates_zero = {k: None for k in rates_ny}
    rows = [
        {
            "case_id": "ny_2025_single_90k",
            "outcome": "ok",
            "monetary": monetary_ny,
            "agi_rates": rates_ny,
            "assumptions": [
                FEDERAL_MEDICARE_WAGES_ID,
                "ny.it201.city_resident_tax_not_included",
            ],
        },
        {
            "case_id": "us_2025_single_0",
            "outcome": "ok",
            "monetary": monetary_zero,
            "agi_rates": rates_zero,
            "assumptions": [],
        },
    ]
    hashes = {
        "us_tax_graph_2024.json": "a" * 64,
        "us_tax_graph_2024.manifest.json": "b" * 64,
        "us_tax_graph_2025.json": "c" * 64,
        "us_tax_graph_2025.manifest.json": "d" * 64,
    }
    return cases, deepcopy(rows), deepcopy(rows), dict(hashes), dict(hashes)


def test_comparator_rejects_dropped_row() -> None:
    """Dropping any row on either side fails closed with ComparatorError."""
    cases, py_rows, js_rows, py_h, js_h = _synthetic_pair()
    with pytest.raises(ComparatorError, match="Dropped 1 node row"):
        compare_runs(cases, py_rows, js_rows[:-1], py_h, js_h)
    with pytest.raises(ComparatorError, match="Dropped 1 python row"):
        compare_runs(cases, py_rows[1:], js_rows, py_h, js_h)


def test_comparator_rejects_duplicate_case_id() -> None:
    """Duplicate case_id rows on either side fail closed with ComparatorError."""
    cases, py_rows, js_rows, py_h, js_h = _synthetic_pair()
    with pytest.raises(ComparatorError, match="Duplicate node case_id"):
        compare_runs(cases, py_rows, [js_rows[0], js_rows[0]], py_h, js_h)


def test_comparator_rejects_artifact_hash_mismatch() -> None:
    """Any graph or manifest SHA-256 mismatch fails closed with ComparatorError."""
    cases, py_rows, js_rows, py_h, js_h = _synthetic_pair()
    js_h["us_tax_graph_2025.json"] = "f" * 64
    with pytest.raises(ComparatorError, match="artifact SHA-256 mismatch"):
        compare_runs(cases, py_rows, js_rows, py_h, js_h)


def test_comparator_detects_single_lost_disclosure() -> None:
    """Stripping one disclosure from one side is detected in assumption_mismatches."""
    cases, py_rows, js_rows, py_h, js_h = _synthetic_pair()
    clean = compare_runs(cases, py_rows, js_rows, py_h, js_h)
    assert clean["counts"]["assumption_mismatches"] == 0

    js_rows[0]["assumptions"].remove("ny.it201.city_resident_tax_not_included")
    mutated = compare_runs(cases, py_rows, js_rows, py_h, js_h)
    assert mutated["counts"]["assumption_mismatches"] == 1
    mismatch = mutated["assumption_mismatches"][0]
    assert mismatch["case_id"] == "ny_2025_single_90k"
    assert mismatch["python_only"] == ["ny.it201.city_resident_tax_not_included"]
    assert mismatch["node_only"] == []


def test_comparator_rejects_unexpected_errors_and_ok_on_refusal() -> None:
    """Unexpected exception pairs, ok-on-refusal, and weak browser errors fail."""
    cases, py_rows, js_rows, py_h, js_h = _synthetic_pair()

    # 1. Both sides raising unexpected exceptions (KeyError / TypeError) on an ok case
    bad_py = deepcopy(py_rows)
    bad_js = deepcopy(js_rows)
    bad_py[0] = {
        "case_id": "ny_2025_single_90k",
        "outcome": "error",
        "error_type": "KeyError",
        "error_code": None,
        "error_message": "'missing'",
    }
    bad_js[0] = {
        "case_id": "ny_2025_single_90k",
        "outcome": "error",
        "error_type": "TypeError",
        "error_code": None,
        "error_message": "Cannot read properties of undefined",
    }
    res_err_on_ok = compare_runs(cases, bad_py, bad_js, py_h, js_h)
    assert res_err_on_ok["counts"]["outcome_mismatches"] == 1
    assert (
        res_err_on_ok["outcome_mismatches"][0]["reason"] == "both_error_on_expected_ok"
    )

    # 2. Refusal case: KeyError + TypeError must NOT count as agreement
    refusal_cases = deepcopy(cases)
    refusal_cases[0].update(
        {
            "category": "refusal_required_fact",
            "expected_outcome": "error",
            "expected_refusal_kind": "required_fact",
            "expected_refusal_evidence": {
                "python_tokens": ["taxable_other_income"],
                "node_tokens": ["state_facts.CA.taxable_other_income"],
            },
        }
    )
    res_unexpected_refusal = compare_runs(refusal_cases, bad_py, bad_js, py_h, js_h)
    assert res_unexpected_refusal["counts"]["outcome_mismatches"] == 1
    assert (
        res_unexpected_refusal["outcome_mismatches"][0]["reason"]
        == "refusal_kind_or_evidence_mismatch"
    )

    # 3. Refusal case: both sides returning ok must fail
    res_ok_on_refusal = compare_runs(refusal_cases, py_rows, js_rows, py_h, js_h)
    assert res_ok_on_refusal["counts"]["outcome_mismatches"] == 1
    assert (
        res_ok_on_refusal["outcome_mismatches"][0]["reason"]
        == "both_ok_on_expected_refusal"
    )

    # 4. Generic BrowserContractError without intended fact evidence must fail
    weak_py = deepcopy(py_rows)
    weak_js = deepcopy(js_rows)
    weak_py[0] = {
        "case_id": "ny_2025_single_90k",
        "outcome": "error",
        "error_type": "UnsupportedInputError",
        "error_code": "required_fact",
        "error_message": "Pass state_facts.CA(taxable_other_income=...)",
    }
    weak_js[0] = {
        "case_id": "ny_2025_single_90k",
        "outcome": "error",
        "error_type": "BrowserContractError",
        "error_code": None,
        "error_message": "Unrelated browser contract violation",
    }
    res_weak_browser = compare_runs(refusal_cases, weak_py, weak_js, py_h, js_h)
    assert res_weak_browser["counts"]["outcome_mismatches"] == 1
    assert res_weak_browser["outcome_mismatches"][0]["node_evidence_matched"] is False


def test_comparator_rejects_missing_keys_and_malformed_values() -> None:
    """Absent keys and non-finite/malformed values fail closed, distinct from null vs 0."""
    cases, py_rows, js_rows, py_h, js_h = _synthetic_pair()

    # Absent monetary key fails closed (must not be coerced to null)
    absent_js = deepcopy(js_rows)
    del absent_js[0]["monetary"]["state_total_tax"]
    with pytest.raises(ComparatorError, match="missing required monetary key"):
        compare_runs(cases, py_rows, absent_js, py_h, js_h)

    # Absent assumptions key fails closed (must not be coerced to [])
    absent_assumptions = deepcopy(js_rows)
    del absent_assumptions[0]["assumptions"]
    with pytest.raises(ComparatorError, match="missing required key 'assumptions'"):
        compare_runs(cases, py_rows, absent_assumptions, py_h, js_h)

    # Runner-reported missing_fields / malformed_fields fail closed
    flagged_missing = deepcopy(js_rows)
    flagged_missing[0]["missing_fields"] = ["state_total_tax"]
    with pytest.raises(ComparatorError, match="missing required key"):
        compare_runs(cases, py_rows, flagged_missing, py_h, js_h)

    flagged_malformed = deepcopy(js_rows)
    flagged_malformed[0]["malformed_fields"] = [
        {"field": "total_tax", "value": "NaN", "type": "number"}
    ]
    with pytest.raises(ComparatorError, match="malformed/non-finite"):
        compare_runs(cases, py_rows, flagged_malformed, py_h, js_h)

    # Non-finite float or boolean value fails closed
    nan_js = deepcopy(js_rows)
    nan_js[0]["monetary"]["total_tax"] = float("nan")
    with pytest.raises(ComparatorError, match="malformed/non-finite monetary"):
        compare_runs(cases, py_rows, nan_js, py_h, js_h)

    bool_js = deepcopy(js_rows)
    bool_js[0]["monetary"]["federal_amt"] = False
    with pytest.raises(ComparatorError, match="malformed/non-finite monetary"):
        compare_runs(cases, py_rows, bool_js, py_h, js_h)

    # Present key with None vs 0.0 is allowed by schema and classified as zero_vs_null
    null_vs_zero_js = deepcopy(js_rows)
    null_vs_zero_js[0]["monetary"]["federal_amt"] = None
    res = compare_runs(cases, py_rows, null_vs_zero_js, py_h, js_h)
    assert res["counts"]["zero_vs_null_diffs"] == 1
    assert res["zero_vs_null_diffs"][0]["field"] == "federal_amt"


def test_comparator_detects_unexpected_disclosure_and_zero_vs_null() -> None:
    """New Node-only disclosures and unexpected zero-vs-null diffs are surfaced."""
    cases, py_rows, js_rows, py_h, js_h = _synthetic_pair()
    js_rows[0]["assumptions"].append("synthetic.unexpected_node_disclosure")
    js_rows[0]["monetary"]["federal_niit"] = None

    mutated = compare_runs(cases, py_rows, js_rows, py_h, js_h)
    assert mutated["counts"]["assumption_mismatches"] == 1
    assert mutated["assumption_mismatches"][0]["node_only"] == [
        "synthetic.unexpected_node_disclosure"
    ]
    assert mutated["counts"]["zero_vs_null_diffs"] == 1
    assert mutated["zero_vs_null_diffs"][0]["jurisdiction"] == "NY"
    assert mutated["zero_vs_null_diffs"][0]["field"] == "federal_niit"


@pytest.mark.requires_graph
def test_explicit_zero_vs_omission_probes() -> None:
    """Explicit zero/false is distinguished from omission for CTC, wages, and OH joint."""
    omitted_ctc = evaluate_return(
        year=2025,
        filing_status="Married/Joint",
        num_dependents=2,
        w2_income=100_000,
        backend="graph",
    )
    explicit_zero_ctc = evaluate_return(
        year=2025,
        filing_status="Married/Joint",
        num_dependents=2,
        num_ctc_dependents=0,
        w2_income=100_000,
        backend="graph",
    )
    assert CTC_QUALIFYING_CHILDREN_ID in [a.id for a in omitted_ctc.assumptions]
    assert CTC_QUALIFYING_CHILDREN_ID not in [
        a.id for a in explicit_zero_ctc.assumptions
    ]
    assert omitted_ctc.federal_total_tax != explicit_zero_ctc.federal_total_tax

    zero_w2 = evaluate_return(
        year=2025, w2_income=0, taxable_interest=20_000, backend="graph"
    )
    pos_w2 = evaluate_return(
        year=2025, w2_income=1, taxable_interest=20_000, backend="graph"
    )
    assert FEDERAL_MEDICARE_WAGES_ID not in [a.id for a in zero_w2.assumptions]
    assert FEDERAL_MEDICARE_WAGES_ID in [a.id for a in pos_w2.assumptions]

    with pytest.raises(UnsupportedInputError) as exc:
        evaluate_return(
            year=2025,
            state="OH",
            filing_status="Married/Joint",
            w2_income=100_000,
            backend="graph",
        )
    assert exc.value.code == "required_fact"
    explicit_false_oh = evaluate_return(
        year=2025,
        state="OH",
        filing_status="Married/Joint",
        w2_income=100_000,
        state_facts=state_facts.OH(spouses_both_have_qualifying_income=False),
        backend="graph",
    )
    assert explicit_false_oh.state_total_tax > 0


@pytest.mark.requires_graph
def test_live_python_vs_packed_node_baseline(tmp_path: Path) -> None:
    """Compare installed Python graph against offline-installed packed Node build."""
    if not node_and_npm_available(ROOT):
        pytest.skip("Node/npm or staged bindings/wasm/js/dist not available")

    consumer_dir = tmp_path / "consumer"
    installed_pkg, _pack_meta = pack_and_install_node_consumer(ROOT, consumer_dir)
    py_hashes = collect_artifact_hashes(installed_python_forms_dir())
    js_hashes = collect_artifact_hashes(installed_pkg / "dist" / "forms")

    node_coverage = query_node_coverage(consumer_dir)
    coverage = compare_coverage(node_coverage)
    assert coverage["node_only_combinations"] == 0
    assert coverage["intersection_combinations"] > 200

    cases = build_case_matrix(node_coverage)
    py_rows = run_python_cases(cases)
    js_rows = run_node_cases(consumer_dir, cases)

    report = compare_runs(cases, py_rows, js_rows, py_hashes, js_hashes)
    assert report["counts"]["total_cases"] == len(cases)
    assert report["counts"]["outcome_mismatches"] == 0, report["outcome_mismatches"][:5]
    assert report["counts"]["numeric_mismatches"] == 0, report["numeric_mismatches"][:5]
    assert report["counts"]["rate_mismatches"] == 0, report["rate_mismatches"][:5]

    # Known baseline gaps remain visible (never masked) and bounded to expected scope.
    assert report["counts"]["assumption_mismatches"] > 0
    assert report["counts"]["zero_vs_null_diffs"] > 0
    zero_null_jurisdictions = {d["jurisdiction"] for d in report["zero_vs_null_diffs"]}
    assert zero_null_jurisdictions <= ({"US"} | {s.value for s in NO_INCOME_TAX_STATES})

    # Non-vacuous live disclosure-loss mutation on cov_2025_NY_single_90k:
    # FEDERAL_MEDICARE_WAGES_ID is shared before mutation; removing only it must
    # surface it in python_only while preserving all pre-mutation NY differences.
    pre_ny = next(
        m
        for m in report["assumption_mismatches"]
        if m["case_id"] == "cov_2025_NY_single_90k"
    )
    assert FEDERAL_MEDICARE_WAGES_ID not in pre_ny["python_only"]
    assert FEDERAL_MEDICARE_WAGES_ID not in pre_ny["node_only"]
    assert "ny.it201.city_resident_tax_not_included" in pre_ny["python_only"]

    mutated_js = deepcopy(js_rows)
    ny_row = next(r for r in mutated_js if r["case_id"] == "cov_2025_NY_single_90k")
    assert FEDERAL_MEDICARE_WAGES_ID in ny_row["assumptions"]
    ny_row["assumptions"].remove(FEDERAL_MEDICARE_WAGES_ID)
    mutated = compare_runs(cases, py_rows, mutated_js, py_hashes, js_hashes)
    post_ny = next(
        m
        for m in mutated["assumption_mismatches"]
        if m["case_id"] == "cov_2025_NY_single_90k"
    )
    assert FEDERAL_MEDICARE_WAGES_ID in post_ny["python_only"]
    assert set(pre_ny["python_only"]) < set(post_ny["python_only"])

    # Live unexpected disclosure and unexpected zero-vs-null mutation on NY.
    unexpected_js = deepcopy(js_rows)
    ny_row2 = next(r for r in unexpected_js if r["case_id"] == "cov_2025_NY_single_90k")
    ny_row2["assumptions"].append("synthetic.unexpected_disclosure")
    ny_row2["monetary"]["federal_amt"] = None
    unexpected_report = compare_runs(
        cases, py_rows, unexpected_js, py_hashes, js_hashes
    )
    post_ny2 = next(
        m
        for m in unexpected_report["assumption_mismatches"]
        if m["case_id"] == "cov_2025_NY_single_90k"
    )
    assert post_ny2["node_only"] == ["synthetic.unexpected_disclosure"]
    assert any(
        d["case_id"] == "cov_2025_NY_single_90k" and d["field"] == "federal_amt"
        for d in unexpected_report["zero_vs_null_diffs"]
    )

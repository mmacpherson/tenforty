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
        )
        add_case(
            f"ca_iso_pos_{year}",
            "refusal_required_fact",
            year,
            "CA",
            "single",
            {"w2_income": 150_000, "incentive_stock_option_gains": 100_000},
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
        for state, js_status, label in (
            ("OH", "married_joint", "oh_mfj_missing_fact"),
            ("VA", "married_joint", "va_mfj_missing_fact"),
            ("MS", "married_joint", "ms_mfj_missing_fact"),
            ("NC", "married_separate", "nc_mfs_missing_fact"),
            ("IN", "single", "in_single_missing_county"),
        ):
            add_case(
                f"refuse_{label}_{year}",
                "refusal_required_fact",
                year,
                state,
                js_status,
                {"w2_income": 100_000},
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
            )

    return cases


def _py_agi_rate(tax: float | None, agi: float | None) -> float | None:
    if tax is None or agi is None or agi <= 0:
        return None
    return tax / agi * 100.0


def run_python_cases(cases: list[dict[str, Any]]) -> list[dict[str, Any]]:
    """Run all synthetic cases through installed Python ``evaluate_return``."""
    results: list[dict[str, Any]] = []
    for case in cases:
        kwargs: dict[str, Any] = {
            "year": case["year"],
            "state": None if case["jurisdiction"] == "US" else case["jurisdiction"],
            "filing_status": case["py_status"],
            "backend": "auto",
            **case["inputs"],
        }
        try:
            res = evaluate_return(**kwargs)
            dumped = res.model_dump()
            agi = dumped["federal_adjusted_gross_income"]
            rates = {
                js_key: _py_agi_rate(dumped[tax_field], agi)
                for tax_field, js_key in AGI_RATE_FIELDS
            }
            results.append(
                {
                    "case_id": case["case_id"],
                    "outcome": "ok",
                    "monetary": {k: dumped[k] for k in COMMON_MONETARY_FIELDS},
                    "agi_rates": rates,
                    "assumptions": sorted(a.id for a in res.assumptions),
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
    const monetary = {};
    for (const k of MONETARY) monetary[k] = res[k] ?? null;
    const agi_rates = {};
    for (const k of AGI_RATES) agi_rates[k] = res[k] ?? null;
    results.push({
      case_id: c.case_id,
      outcome: "ok",
      monetary,
      agi_rates,
      assumptions: (res.assumptions ?? []).map((a) => a.id).sort(),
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

        if py["outcome"] != js["outcome"]:
            outcome_mismatches.append(
                {
                    "case_id": cid,
                    "category": case["category"],
                    "year": case["year"],
                    "jurisdiction": case["jurisdiction"],
                    "status": case["js_status"],
                    "python": py,
                    "node": js,
                }
            )
            continue

        if py["outcome"] == "error":
            both_error += 1
            continue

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


@pytest.mark.requires_graph
def test_explicit_zero_vs_omission_probes() -> None:
    """Explicit zero/false is distinguished from omission for CTC, wages, and OH joint."""
    omitted_ctc = evaluate_return(
        year=2025,
        filing_status="Married/Joint",
        num_dependents=2,
        w2_income=100_000,
    )
    explicit_zero_ctc = evaluate_return(
        year=2025,
        filing_status="Married/Joint",
        num_dependents=2,
        num_ctc_dependents=0,
        w2_income=100_000,
    )
    assert CTC_QUALIFYING_CHILDREN_ID in [a.id for a in omitted_ctc.assumptions]
    assert CTC_QUALIFYING_CHILDREN_ID not in [
        a.id for a in explicit_zero_ctc.assumptions
    ]
    assert omitted_ctc.federal_total_tax != explicit_zero_ctc.federal_total_tax

    zero_w2 = evaluate_return(year=2025, w2_income=0, taxable_interest=20_000)
    pos_w2 = evaluate_return(year=2025, w2_income=1, taxable_interest=20_000)
    assert FEDERAL_MEDICARE_WAGES_ID not in [a.id for a in zero_w2.assumptions]
    assert FEDERAL_MEDICARE_WAGES_ID in [a.id for a in pos_w2.assumptions]

    with pytest.raises(UnsupportedInputError) as exc:
        evaluate_return(
            year=2025,
            state="OH",
            filing_status="Married/Joint",
            w2_income=100_000,
        )
    assert exc.value.code == "required_fact"
    explicit_false_oh = evaluate_return(
        year=2025,
        state="OH",
        filing_status="Married/Joint",
        w2_income=100_000,
        state_facts=state_facts.OH(spouses_both_have_qualifying_income=False),
    )
    assert explicit_false_oh.state_total_tax > 0


@pytest.mark.requires_graph
def test_live_python_vs_packed_node_baseline(tmp_path: Path) -> None:
    """Compare installed Python graph against offline-installed packed Node build."""
    if not node_and_npm_available(ROOT):
        pytest.skip("Node/npm or staged bindings/wasm/js/dist not available")

    consumer_dir = tmp_path / "consumer"
    installed_pkg, _pack_meta = pack_and_install_node_consumer(ROOT, consumer_dir)
    py_hashes = collect_artifact_hashes(ROOT / "src" / "tenforty" / "forms")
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
    # Prove the live comparator detects a deliberately lost disclosure on a real NY case.
    mutated_js = deepcopy(js_rows)
    ny_row = next(r for r in mutated_js if r["case_id"] == "cov_2025_NY_single_90k")
    ny_row["assumptions"] = []
    mutated = compare_runs(cases, py_rows, mutated_js, py_hashes, js_hashes)
    assert any(
        m["case_id"] == "cov_2025_NY_single_90k"
        and "ny.it201.city_resident_tax_not_included" in m["python_only"]
        for m in mutated["assumption_mismatches"]
    )

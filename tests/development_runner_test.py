"""Tests for the test-only development-year Python runner (tenforty-zymk.6).

Rebuilds raw household requests from the independent expected-value CSV files
(never from replay JSON), verifies admission/preparation/evaluation guards and
artifact authentication, and confirms public entry points still refuse 2026.
"""

from __future__ import annotations

import csv
import hashlib
import json
import math
from copy import deepcopy
from decimal import Decimal
from pathlib import Path
from typing import Any

import pytest
from pydantic import ValidationError

import tenforty
from tests.development_runner import (
    DEVELOPMENT_DIR,
    DevelopmentRefusalError,
    DevelopmentReturnRequest,
    LoadedDevelopmentYear,
    admit_and_prepare,
    evaluate_development_return,
    load_development_year,
)

FIXTURES_DIR = Path(__file__).parent / "fixtures"


def _household_policy(
    loaded: LoadedDevelopmentYear, filing_status: str
) -> dict[str, Any]:
    (policy,) = [
        h for h in loaded.coverage["households"] if h["filing_status"] == filing_status
    ]
    return policy


def _base_request(
    loaded: LoadedDevelopmentYear,
    filing_status: str,
    w2_boxes: dict[str, dict[int, Any]],
    *,
    route: str | None = None,
    confirmations: dict[str, Any] | None = None,
    exclusions: dict[str, Any] | None = None,
    spouse_confirmations: dict[str, Any] | None = None,
    variant: str | None = None,
    variant_amounts: dict[str, dict[str, Any]] | None = None,
) -> DevelopmentReturnRequest:
    policy = _household_policy(loaded, filing_status)
    return DevelopmentReturnRequest(
        filing_status=filing_status,
        route=policy["required_route"] if route is None else route,
        confirmations=(
            {name: True for name in policy["confirm_true"]}
            if confirmations is None
            else confirmations
        ),
        exclusions=(
            {name: True for name in policy["exclude_true"]}
            if exclusions is None
            else exclusions
        ),
        spouse_confirmations=(
            {name: True for name in policy["spouse_confirm_true"]}
            if spouse_confirmations is None
            else spouse_confirmations
        ),
        w2_boxes=w2_boxes,
        variant=variant,
        variant_amounts={} if variant_amounts is None else variant_amounts,
    )


def _read_csv(relative: str) -> list[dict[str, str]]:
    with (FIXTURES_DIR / relative).open(encoding="utf-8") as stream:
        return list(csv.DictReader(stream))


def _confirmation_names(value):
    if isinstance(value, list):
        for child in value:
            yield from _confirmation_names(child)
    elif isinstance(value, dict):
        for key, child in value.items():
            if key == "confirmation_descriptions":
                continue
            if key.endswith(("confirmation", "confirmations", "_true", "_false")):
                yield from [child] if isinstance(child, str) else child
            else:
                yield from _confirmation_names(child)


@pytest.mark.requires_graph
def test_all_development_confirmations_have_words():
    """Walk the household variants as well as the combined policies."""
    coverage = load_development_year(2026).coverage
    names = set(_confirmation_names(coverage))
    assert {
        "ResidentAllYear",
        "NoIncome",
        "EligibleSaversNoDistributions",
        "ClaimableStatusVerified",
        "Box5EqualsBox1CoveredWagesCappedAnnualFICA",
    } <= names
    # These conditional flags are selected by preparation at the point of use.
    names.update(
        {
            "CoveredWagesEqualCappedBox1",
            "SignedLine9Verified",
            "RentalNotBusiness461",
            "EICDisallowedOnly",
            "SpouseItemizes",
            "SpouseNotItemizing",
            "SpouseNoGrossIncomeNotFilingNotClaimable",
        }
    )
    descriptions = coverage["confirmation_descriptions"]
    assert names <= descriptions.keys()
    for name in names:
        assert isinstance(descriptions[name], str) and descriptions[name].strip(), name


@pytest.mark.requires_graph
def test_full_year_residency_per_filer():
    """Every base or variant must reject a missing or non-true answer by name."""
    loaded = load_development_year(2026)
    question = loaded.coverage["confirmation_descriptions"]["ResidentAllYear"]
    assert "6013(g)" in question and "1040-NR" in question
    for household in loaded.coverage["households"]:
        status = household["filing_status"]
        variants = {
            name: spec
            for name, spec in household.items()
            if isinstance(spec, dict) and "required_amounts" in spec
        }
        if "required_variant" not in household:
            variants[None] = {}
        assert variants
        for variant, spec in variants.items():
            flags = {
                bucket: dict.fromkeys(spec.get(key, household[key]), True)
                for bucket, key in (
                    ("confirmations", "confirm_true"),
                    ("spouse_confirmations", "spouse_confirm_true"),
                    ("exclusions", "exclude_true"),
                )
            }
            for bucket in ("confirmations", "spouse_confirmations"):
                required = bucket == "confirmations" or status == "Married/Joint"
                assert ("ResidentAllYear" in flags[bucket]) == required, (
                    status,
                    variant,
                    bucket,
                )
                if not required:
                    continue
                for invalid in (
                    {},
                    {"ResidentAllYear": False},
                    {"ResidentAllYear": None},
                    {"ResidentAllYear": 1},
                ):
                    answers = flags[bucket].copy()
                    del answers["ResidentAllYear"]
                    answers.update(invalid)
                    # Admission checks confirmations before asking for any amounts.
                    request = _base_request(
                        loaded,
                        status,
                        {},
                        variant=variant,
                        **(flags | {bucket: answers}),
                    )
                    with pytest.raises(DevelopmentRefusalError) as exc:
                        admit_and_prepare(loaded, request)
                    assert (exc.value.stage, exc.value.field) == (
                        "admit",
                        f"{bucket}.ResidentAllYear",
                    ), (status, variant)


@pytest.mark.requires_graph
def test_development_2026_independent_fixtures_and_controls():
    """Rebuild all 79 raw requests from independent CSVs + controls (54 admitted, 25 refused)."""
    loaded = load_development_year(2026)

    wages_rows = _read_csv("wages-2026/cases.csv")
    amt_rows = _read_csv("form6251-2026/cases.csv")
    joint_rows = _read_csv("joint-wages-2026/cases.csv")
    assert len(wages_rows) == 21
    assert len(amt_rows) == 23
    assert len(joint_rows) == 27

    single_policy = _household_policy(loaded, "Single")
    single_box5_max = Decimal("200000")

    # Explicit expected refusal IDs independent of the manifest bounds.
    expected_single_wages_refused = {f"W0{i}" for i in range(1, 8)}
    expected_single_amt_refused = {"A01", "A02", *(f"A{i}" for i in range(17, 24))}
    expected_joint_refused = {"J01": "box1", "J21": "box1", "J27": "box5"}

    admitted = 0
    refused = 0

    # 1. Single wages-2026/cases.csv (21 cases) + form6251-2026/cases.csv (23 cases)
    for source_name, rows, refused_ids in (
        ("wages-2026", wages_rows, expected_single_wages_refused),
        ("form6251-2026", amt_rows, expected_single_amt_refused),
    ):
        for row in rows:
            wages = Decimal(row["wages"])
            medicare = min(wages, single_box5_max)
            req = _base_request(
                loaded,
                "Single",
                {"primary": {1: wages, 5: medicare}},
            )
            if row["id"] not in refused_ids:
                result = evaluate_development_return(loaded, req)
                assert result == pytest.approx(float(row["L24a"]), abs=1e-8, rel=0), (
                    source_name,
                    row["id"],
                )
                admitted += 1
            else:
                with pytest.raises(DevelopmentRefusalError) as exc_info:
                    evaluate_development_return(loaded, req)
                assert exc_info.value.stage == "admit", (source_name, row["id"])
                assert exc_info.value.field == "box1", (source_name, row["id"])
                refused += 1

    # 2. Explicit Single controls (8 cases built around W12 = $50,000)
    w12 = next(row for row in wages_rows if row["id"] == "W12")
    w12_wages = Decimal(w12["wages"])
    w12_l24a = float(w12["L24a"])

    controls: list[tuple[str, DevelopmentReturnRequest, float | None, str | None]] = [
        (
            "missing-box5",
            _base_request(loaded, "Single", {"primary": {1: w12_wages}}),
            None,
            "w2_boxes.primary.5",
        ),
        (
            "missing-amt",
            _base_request(
                loaded,
                "Single",
                {"primary": {1: w12_wages, 5: w12_wages}},
                exclusions={
                    name: True
                    for name in single_policy["exclude_true"]
                    if name != "NoOtherAMTItems"
                },
            ),
            None,
            "exclusions.NoOtherAMTItems",
        ),
        (
            "missing-method",
            _base_request(
                loaded,
                "Single",
                {"primary": {1: w12_wages, 5: w12_wages}},
                route="ScheduleD",
            ),
            None,
            "route",
        ),
        (
            "missing-household",
            _base_request(
                loaded,
                "Single",
                {"primary": {1: w12_wages, 5: w12_wages}},
                confirmations={
                    name: True
                    for name in single_policy["confirm_true"]
                    if name != "Under65"
                },
            ),
            None,
            "confirmations.Under65",
        ),
        (
            "high-box5",
            _base_request(
                loaded,
                "Single",
                {"primary": {1: w12_wages, 5: Decimal("200000.01")}},
            ),
            None,
            "box5",
        ),
        (
            "negative-box5",
            _base_request(
                loaded,
                "Single",
                {"primary": {1: w12_wages, 5: Decimal("-0.01")}},
            ),
            None,
            "w2_boxes.primary.5",
        ),
        (
            "box5-limit",
            _base_request(
                loaded,
                "Single",
                {"primary": {1: w12_wages, 5: Decimal("200000")}},
            ),
            w12_l24a,
            None,
        ),
        (
            "box5-zero",
            _base_request(
                loaded,
                "Single",
                {"primary": {1: w12_wages, 5: Decimal("0")}},
            ),
            w12_l24a,
            None,
        ),
    ]
    assert len(controls) == 8

    for control_id, req, expected_tax, expected_field in controls:
        if expected_tax is not None:
            result = evaluate_development_return(loaded, req)
            assert result == pytest.approx(expected_tax, abs=1e-8, rel=0), control_id
            admitted += 1
        else:
            with pytest.raises(DevelopmentRefusalError) as exc_info:
                evaluate_development_return(loaded, req)
            assert exc_info.value.stage == "admit", control_id
            assert exc_info.value.field == expected_field, control_id
            refused += 1

    # 3. Joint wages (joint-wages-2026/cases.csv, 27 cases)
    for row in joint_rows:
        box1a = Decimal(row["box1a"])
        box1b = Decimal(row["box1b"])
        box5a = Decimal(row["box5a"])
        box5b = Decimal(row["box5b"])
        req = _base_request(
            loaded,
            "Married/Joint",
            {
                "primary": {1: box1a, 5: box5a},
                "spouse": {1: box1b, 5: box5b},
            },
        )
        expected_refusal_field = expected_joint_refused.get(row["id"])
        if expected_refusal_field is None:
            result = evaluate_development_return(loaded, req)
            assert result == pytest.approx(float(row["L24a"]), abs=1e-8, rel=0), row[
                "id"
            ]
            admitted += 1
        else:
            with pytest.raises(DevelopmentRefusalError) as exc_info:
                evaluate_development_return(loaded, req)
            assert exc_info.value.stage == "admit", row["id"]
            assert exc_info.value.field == expected_refusal_field, row["id"]
            refused += 1

    assert admitted == 54
    assert refused == 25


@pytest.mark.requires_graph
@pytest.mark.parametrize("filing_status", ["Single", "Married/Joint"])
def test_every_omitted_false_or_non_bool_fact_refuses(filing_status):
    """Every declared confirmation, exclusion, and spouse confirmation must be literal True."""
    loaded = load_development_year(2026)
    policy = _household_policy(loaded, filing_status)
    w2_boxes = (
        {"primary": {1: 50_000, 5: 50_000}}
        if filing_status == "Single"
        else {
            "primary": {1: 30_000, 5: 30_000},
            "spouse": {1: 20_000, 5: 20_000},
        }
    )

    for bucket, names in (
        ("confirmations", policy["confirm_true"]),
        ("exclusions", policy["exclude_true"]),
        ("spouse_confirmations", policy["spouse_confirm_true"]),
    ):
        for name in names:
            # Omitted
            omitted = {k: True for k in names if k != name}
            req_omitted = _base_request(
                loaded, filing_status, w2_boxes, **{bucket: omitted}
            )
            with pytest.raises(DevelopmentRefusalError) as exc_info:
                evaluate_development_return(loaded, req_omitted)
            assert exc_info.value.stage == "admit"
            assert exc_info.value.field == f"{bucket}.{name}"

            # Explicit False and non-boolean truthy value (1)
            for bad_value in (False, 1, "true", None):
                mutated = {k: True for k in names}
                mutated[name] = bad_value
                req_bad = _base_request(
                    loaded, filing_status, w2_boxes, **{bucket: mutated}
                )
                with pytest.raises(DevelopmentRefusalError) as exc_info:
                    evaluate_development_return(loaded, req_bad)
                assert exc_info.value.stage == "admit"
                assert exc_info.value.field == f"{bucket}.{name}"


@pytest.mark.requires_graph
def test_admission_rejects_extra_contradictory_nonfinite_boolean_and_precision_inputs():
    """Admission enforces strict keys, types, finiteness, sign, and whole_cents rules."""
    loaded = load_development_year(2026)
    single_boxes = {"primary": {1: 50_000, 5: 50_000}}
    joint_boxes = {
        "primary": {1: 30_000, 5: 30_000},
        "spouse": {1: 20_000, 5: 20_000},
    }

    # Unknown filing status
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        evaluate_development_return(
            loaded,
            DevelopmentReturnRequest(
                filing_status="Unsupported",
                route="Ordinary",
                confirmations={},
                exclusions={},
                w2_boxes=single_boxes,
            ),
        )
    assert exc_info.value.stage == "admit"
    assert exc_info.value.field == "filing_status"

    # Extra confirmation / exclusion / spouse confirmation on Single
    single_policy = _household_policy(loaded, "Single")
    for kwargs, expected_field in [
        (
            {
                "confirmations": {
                    **{k: True for k in single_policy["confirm_true"]},
                    "ExtraFlag": True,
                }
            },
            "confirmations.ExtraFlag",
        ),
        (
            {
                "exclusions": {
                    **{k: True for k in single_policy["exclude_true"]},
                    "ExtraExcl": True,
                }
            },
            "exclusions.ExtraExcl",
        ),
        (
            {"spouse_confirmations": {"Under65": True}},
            "spouse_confirmations.Under65",
        ),
    ]:
        with pytest.raises(DevelopmentRefusalError) as exc_info:
            evaluate_development_return(
                loaded, _base_request(loaded, "Single", single_boxes, **kwargs)
            )
        assert exc_info.value.stage == "admit"
        assert exc_info.value.field == expected_field

    # Contradictory / extra W-2 owner on Single (spouse supplied when inactive)
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        evaluate_development_return(
            loaded,
            _base_request(
                loaded,
                "Single",
                {"primary": {1: 50_000, 5: 50_000}, "spouse": {1: 0, 5: 0}},
            ),
        )
    assert exc_info.value.field == "w2_boxes.spouse"

    # Extra W-2 box number
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        evaluate_development_return(
            loaded,
            _base_request(loaded, "Single", {"primary": {1: 50_000, 5: 50_000, 2: 0}}),
        )
    assert exc_info.value.field == "w2_boxes.primary.2"

    # Boolean-as-number and non-finite amounts
    for bad_val in (True, False, math.nan, math.inf, -math.inf, "50000", None):
        with pytest.raises(DevelopmentRefusalError) as exc_info:
            evaluate_development_return(
                loaded,
                _base_request(loaded, "Single", {"primary": {1: bad_val, 5: 50_000}}),
            )
        assert exc_info.value.stage == "admit"
        assert exc_info.value.field == "w2_boxes.primary.1"

    # Per-owner positive box 1 check on Joint (spouse box 1 == 0 refused even if total in range)
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        evaluate_development_return(
            loaded,
            _base_request(
                loaded,
                "Married/Joint",
                {"primary": {1: 50_000, 5: 50_000}, "spouse": {1: 0, 5: 0}},
            ),
        )
    assert exc_info.value.field == "w2_boxes.spouse.1"

    # Whole-cents enforced on Married/Joint (whole_cents=True), including
    # over-precise Decimals that would round under the ambient 28-digit context.
    for sub_cent in (
        Decimal("30000.005"),
        Decimal("30000.00000000000000000000000000001"),
    ):
        with pytest.raises(DevelopmentRefusalError) as exc_info:
            evaluate_development_return(
                loaded,
                _base_request(
                    loaded,
                    "Married/Joint",
                    {
                        "primary": {1: sub_cent, 5: 30_000},
                        "spouse": {1: 20_000, 5: 20_000},
                    },
                ),
            )
        assert exc_info.value.stage == "admit"
        assert exc_info.value.field == "w2_boxes.primary.1"

    # Huge integers / Decimals that overflow float64 refuse cleanly at admit.
    for huge_val in (10**400, Decimal("1e400")):
        with pytest.raises(DevelopmentRefusalError) as exc_info:
            evaluate_development_return(
                loaded,
                _base_request(loaded, "Single", {"primary": {1: huge_val, 5: 50_000}}),
            )
        assert exc_info.value.stage == "admit"
        assert exc_info.value.field == "w2_boxes.primary.1"

    # Single has whole_cents=False, so sub-cent finite amount within bounds is admitted
    prepared_single = admit_and_prepare(
        loaded,
        _base_request(loaded, "Single", {"primary": {1: 50_000.005, 5: 50_000.005}}),
    )
    assert prepared_single.node_inputs["wages_First"] == 50_000.005

    # Variant amounts without explicit variant are refused (never auto-selected)
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        evaluate_development_return(
            loaded,
            _base_request(
                loaded,
                "Married/Joint",
                joint_boxes,
                variant_amounts={"primary": {"contributions": 1000}},
            ),
        )
    assert exc_info.value.field == "variant_amounts"


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("fault", "expected_field"),
    [
        ("wrong_stage", "stage"),
        ("missing_stage", "stage"),
        ("wrong_manifest_year", "year"),
        ("wrong_meta_year", "meta.year"),
        ("wrong_manifest_schema", "schema_version"),
        ("wrong_meta_schema", "schema_version"),
        ("bad_digest", "graph_sha256"),
        ("tampered_graph_bytes", "graph_sha256"),
        ("missing_graph", "graph"),
        ("missing_manifest", "manifest"),
    ],
)
def test_loader_refuses_corrupted_development_artifacts(
    tmp_path, fault, expected_field
):
    """Any stage, year, schema_version, or digest mismatch refuses before graph use."""
    src_graph = DEVELOPMENT_DIR / "us_tax_graph_2026.json"
    src_manifest = DEVELOPMENT_DIR / "us_tax_graph_2026.manifest.json"
    dst_graph = tmp_path / src_graph.name
    dst_manifest = tmp_path / src_manifest.name

    graph_bytes = src_graph.read_bytes()
    manifest = json.loads(src_manifest.read_bytes())

    if fault == "wrong_stage":
        manifest["stage"] = "released"
    elif fault == "missing_stage":
        manifest.pop("stage", None)
    elif fault == "wrong_manifest_year":
        manifest["year"] = 2025
    elif fault == "wrong_meta_year":
        graph_obj = json.loads(graph_bytes)
        graph_obj["meta"]["year"] = 2025
        graph_bytes = json.dumps(graph_obj).encode("utf-8")
        manifest["graph_sha256"] = hashlib.sha256(graph_bytes).hexdigest()
    elif fault == "wrong_manifest_schema":
        manifest["schema_version"] = 2
    elif fault == "wrong_meta_schema":
        graph_obj = json.loads(graph_bytes)
        graph_obj["meta"]["schema_version"] = 2
        graph_bytes = json.dumps(graph_obj).encode("utf-8")
        manifest["graph_sha256"] = hashlib.sha256(graph_bytes).hexdigest()
    elif fault == "bad_digest":
        manifest["graph_sha256"] = "0" * 64
    elif fault == "tampered_graph_bytes":
        graph_bytes = graph_bytes + b" "

    if fault != "missing_graph":
        dst_graph.write_bytes(graph_bytes)
    if fault != "missing_manifest":
        dst_manifest.write_bytes(json.dumps(manifest).encode("utf-8"))

    with pytest.raises(DevelopmentRefusalError) as exc_info:
        load_development_year(2026, development_dir=tmp_path)
    assert exc_info.value.stage == "load"
    assert exc_info.value.field == expected_field


@pytest.mark.requires_graph
def test_evaluator_refuses_nonzero_require_zero_guard():
    """S01 stipulates line 16 so AMT (us_form_6251_A11) > 0; runner must refuse."""
    from tests.development_runner import DevelopmentGraph

    loaded = load_development_year(2026)
    (control,) = _read_csv("form6251-2026/synthetic.csv")
    assert control["id"] == "S01"

    raw = json.loads((DEVELOPMENT_DIR / "us_tax_graph_2026.json").read_bytes())
    (regular,) = [
        n for n in raw["nodes"].values() if n.get("name") == "us_1040_L16_ordinary_tax"
    ]
    regular["op"] = {"type": "literal", "value": {"n": control["L16"], "d": "1"}}
    mutated = LoadedDevelopmentYear(
        year=loaded.year,
        graph=DevelopmentGraph.from_json(json.dumps(raw)),
        manifest=loaded.manifest,
        coverage=loaded.coverage,
        graph_sha256=loaded.graph_sha256,
    )
    wages = Decimal(control["wages"])
    req = _base_request(mutated, "Single", {"primary": {1: wages, 5: wages}})
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        evaluate_development_return(mutated, req)
    assert exc_info.value.stage == "evaluate"
    assert exc_info.value.field == "us_form_6251_A11"


@pytest.mark.requires_graph
def test_development_2026_hsa_households_independent_csv():
    """Rebuild G01-G27 from the independent HSA CSV and check total tax or the exact guard."""
    loaded = load_development_year(2026)
    rows = _read_csv("hsa-households-2026/cases.csv")
    assert [row["id"] for row in rows] == [f"G{i:02}" for i in range(1, 28)]
    excess = {"G04", "G05", "G07", "G11", "G20", "G21", "G25"}
    for row in rows:
        key = row["id"]
        status = {"single": "Single", "mfj": "Married/Joint"}[row["status"]]
        policy = _household_policy(loaded, status)["hsa"]
        boxes = {}
        amounts = {}
        for owner, col in (("primary", "A"), ("spouse", "B")):
            if owner == "spouse" and status == "Single":
                continue
            wages = Decimal(row["wages" + col])
            boxes[owner] = {1: wages, 5: wages}
            coverage = row[col + "_cov"]
            amounts[owner] = {
                "family_coverage": int(coverage == "family"),
                "age_55_or_older": int(row[col + "_age55"] == "yes"),
                "direct": Decimal(row[col + "_L2"]) if coverage else 0,
                "w2_box12_code_w": Decimal(row[col + "_L9"]) if coverage else 0,
            }
        if status == "Married/Joint":
            both = bool(row["B_cov"])
            split = both and "family" in (row["A_cov"], row["B_cov"])
            # The agreed primary allocation is an input only for a shared family limit.
            amounts["both"] = {
                "two_hsas": int(both),
                "primary_family_allocation": Decimal(row["A_L6"]) if split else 0,
            }
        request = _base_request(
            loaded,
            status,
            boxes,
            confirmations=dict.fromkeys(policy["confirm_true"], True),
            variant="hsa",
            variant_amounts=amounts,
        )
        if key in excess or key == "G16":
            guard = (
                "us_form_8889_Excess" if key in excess else "us_schedule_1_LowAGI_eic"
            )
            with pytest.raises(DevelopmentRefusalError) as exc:
                evaluate_development_return(loaded, request)
            assert (exc.value.stage, exc.value.field) == ("evaluate", guard), key
        else:
            result = evaluate_development_return(loaded, request)
            assert result == pytest.approx(float(row["L24a"]), abs=1e-8, rel=0), key


@pytest.mark.requires_graph
def test_development_2026_saver_households_independent_csv():
    """Rebuild all 26 H01-H26 saver-credit requests directly from independent CSV."""
    loaded = load_development_year(2026)
    rows = _read_csv("saver-households-2026/cases.csv")
    assert [row["id"] for row in rows] == [f"H{i:02}" for i in range(1, 27)]

    for row in rows:
        is_single = row["status"] == "single"
        filing_status = "Single" if is_single else "Married/Joint"
        policy = _household_policy(loaded, filing_status)
        saver = policy["saver_credit"]

        w2_boxes: dict[str, dict[int, Any]] = {
            "primary": {1: Decimal(row["box1A"]), 5: Decimal(row["box5A"])}
        }
        variant_amounts: dict[str, dict[str, Any]] = {
            "primary": {
                "roth_ira": Decimal(row["rothA"]),
                "w2_box12_code_d": Decimal(row["deferralA"]),
                "prior_distributions_owner_only": Decimal(row["onlyA"]),
            }
        }
        if not is_single:
            w2_boxes["spouse"] = {
                1: Decimal(row["box1B"]),
                5: Decimal(row["box5B"]),
            }
            variant_amounts["spouse"] = {
                "roth_ira": Decimal(row["rothB"]),
                "w2_box12_code_d": Decimal(row["deferralB"]),
                "prior_distributions_owner_only": Decimal(row["onlyB"]),
            }
            variant_amounts["both"] = {
                "prior_distributions_joint_years": Decimal(row["shared"]),
            }

        req = _base_request(
            loaded,
            filing_status,
            w2_boxes,
            confirmations={name: True for name in saver["confirm_true"]},
            spouse_confirmations={name: True for name in saver["spouse_confirm_true"]},
            variant="saver_credit",
            variant_amounts=variant_amounts,
        )
        result = evaluate_development_return(loaded, req)
        assert result == pytest.approx(float(row["L24a"]), abs=1e-8, rel=0), row["id"]


@pytest.mark.requires_graph
def test_saver_credit_variant_refusals_and_no_auto_selection():
    """Ordinary path zeroes inactive_saver_zero; saver_credit never auto-selects and checks bounds."""
    loaded = load_development_year(2026)
    single = _household_policy(loaded, "Single")
    saver = single["saver_credit"]
    single_boxes = {"primary": {1: 35_000, 5: 35_000}}
    valid_saver_amounts = {
        "primary": {
            "roth_ira": Decimal("0"),
            "w2_box12_code_d": Decimal("0"),
            "prior_distributions_owner_only": Decimal("0"),
        }
    }

    # 1. Ordinary path (variant=None) zeroes all 7 inactive_saver_zero inputs.
    ordinary_req = _base_request(loaded, "Single", single_boxes)
    prepared_ordinary = admit_and_prepare(loaded, ordinary_req)
    for logical_name in single["inactive_saver_zero"]:
        node_name = loaded.coverage["input_nodes"][logical_name]
        assert prepared_ordinary.node_inputs[node_name] == 0.0

    # 2. Supplying variant_amounts without variant="saver_credit" refuses (never auto-selected).
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        admit_and_prepare(
            loaded,
            _base_request(
                loaded,
                "Single",
                single_boxes,
                variant_amounts=valid_saver_amounts,
            ),
        )
    assert exc_info.value.stage == "admit"
    assert exc_info.value.field == "variant_amounts"

    # 3. Unknown variant refuses.
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        admit_and_prepare(
            loaded,
            _base_request(loaded, "Single", single_boxes, variant="nonexistent"),
        )
    assert exc_info.value.stage == "admit"
    assert exc_info.value.field == "variant"

    # 4. Explicit saver_credit rejects missing, extra, negative, bool, non-finite, sub-cent amounts.
    saver_confirms = {name: True for name in saver["confirm_true"]}
    for bad_amounts in (
        {},
        {"primary": {"roth_ira": 0, "w2_box12_code_d": 0}},
        {
            **valid_saver_amounts,
            "spouse": {
                "roth_ira": 0,
                "w2_box12_code_d": 0,
                "prior_distributions_owner_only": 0,
            },
        },
        {
            "primary": {
                "roth_ira": -1,
                "w2_box12_code_d": 0,
                "prior_distributions_owner_only": 0,
            }
        },
        {
            "primary": {
                "roth_ira": True,
                "w2_box12_code_d": 0,
                "prior_distributions_owner_only": 0,
            }
        },
        {
            "primary": {
                "roth_ira": math.inf,
                "w2_box12_code_d": 0,
                "prior_distributions_owner_only": 0,
            }
        },
        {
            "primary": {
                "roth_ira": Decimal("100.005"),
                "w2_box12_code_d": 0,
                "prior_distributions_owner_only": 0,
            }
        },
        {
            "primary": {
                "roth_ira": Decimal("1.00000000000000000000000000001"),
                "w2_box12_code_d": 0,
                "prior_distributions_owner_only": 0,
            }
        },
        {
            "primary": {
                "roth_ira": 10**400,
                "w2_box12_code_d": 0,
                "prior_distributions_owner_only": 0,
            }
        },
        {
            "primary": {
                "roth_ira": Decimal("1e400"),
                "w2_box12_code_d": 0,
                "prior_distributions_owner_only": 0,
            }
        },
    ):
        with pytest.raises(DevelopmentRefusalError) as exc_info:
            admit_and_prepare(
                loaded,
                _base_request(
                    loaded,
                    "Single",
                    single_boxes,
                    confirmations=saver_confirms,
                    variant="saver_credit",
                    variant_amounts=bad_amounts,
                ),
            )
        assert exc_info.value.stage == "admit"

    # 5. Saver credit rejects ordinary NoCredits flag and any omitted/False saver confirmation.
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        admit_and_prepare(
            loaded,
            _base_request(
                loaded,
                "Single",
                single_boxes,
                confirmations={**saver_confirms, "NoCredits": True},
                variant="saver_credit",
                variant_amounts=valid_saver_amounts,
            ),
        )
    assert exc_info.value.stage == "admit"
    assert exc_info.value.field == "confirmations.NoCredits"

    for required_flag in ("AtLeast18", "NotStudent", "NotClaimed", "NoOtherCredits"):
        mutated = {**saver_confirms, required_flag: False}
        with pytest.raises(DevelopmentRefusalError) as exc_info:
            admit_and_prepare(
                loaded,
                _base_request(
                    loaded,
                    "Single",
                    single_boxes,
                    confirmations=mutated,
                    variant="saver_credit",
                    variant_amounts=valid_saver_amounts,
                ),
            )
        assert exc_info.value.stage == "admit"
        assert exc_info.value.field == f"confirmations.{required_flag}"

    # 6. Selecting one variant replaces only its own inactive_*_zero key and preserves others.
    multi_cov = deepcopy(loaded.coverage)
    multi_single = next(
        h for h in multi_cov["households"] if h["filing_status"] == "Single"
    )
    # Exercise inheritance even if the saver variant stops restating the HSA list.
    del multi_single["saver_credit"]["inactive_hsa_zero"]
    multi_loaded = LoadedDevelopmentYear(
        year=loaded.year,
        graph=loaded.graph,
        manifest=loaded.manifest,
        coverage=multi_cov,
        graph_sha256=loaded.graph_sha256,
    )
    prepared_multi = admit_and_prepare(
        multi_loaded,
        _base_request(
            multi_loaded,
            "Single",
            single_boxes,
            confirmations=saver_confirms,
            variant="saver_credit",
            variant_amounts=valid_saver_amounts,
        ),
    )
    assert multi_single["inactive_hsa_zero"]
    for key in multi_single["inactive_hsa_zero"]:
        assert prepared_multi.node_inputs[multi_cov["input_nodes"][key]] == 0.0


@pytest.mark.requires_graph
def test_household_required_variant_and_variant_overrides_and_count_total():
    """Verify required_variant, variant overrides (exclude_true/box1/whole_cents), and count_total."""
    loaded = load_development_year(2026)
    cov = deepcopy(loaded.coverage)
    single = next(h for h in cov["households"] if h["filing_status"] == "Single")

    # Configure a synthetic required variant overriding exclude_true, box1, whole_cents,
    # and enforcing count_total across two required_amounts keys.
    single["required_variant"] = "saver_credit"
    saver = single["saver_credit"]
    saver["exclude_true"] = ["NoOtherAMTItems"]
    saver["box1"] = {
        "positive_per_owner": True,
        "total_min_inclusive": 25_000,
        "total_max_inclusive": 100_000,
    }
    saver["whole_cents"] = True
    saver["amounts_whole_cents"] = False
    saver["count_total"] = {
        "keys": ["us_form_8880_L1a", "us_form_8880_L2a"],
        "min": 1,
        "max": 3,
    }
    gated = LoadedDevelopmentYear(
        year=loaded.year,
        graph=loaded.graph,
        manifest=loaded.manifest,
        coverage=cov,
        graph_sha256=loaded.graph_sha256,
    )
    valid_boxes = {"primary": {1: Decimal("35000"), 5: Decimal("35000")}}
    saver_confirms = {name: True for name in saver["confirm_true"]}
    saver_excludes = {"NoOtherAMTItems": True}
    valid_amounts = {
        "primary": {
            "roth_ira": Decimal("1"),
            "w2_box12_code_d": Decimal("1"),
            "prior_distributions_owner_only": Decimal("0"),
        }
    }

    # 1. required_variant refuses variant=None and any other variant (e.g. "hsa").
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        admit_and_prepare(gated, _base_request(gated, "Single", valid_boxes))
    assert exc_info.value.stage == "admit"
    assert exc_info.value.field == "variant"

    with pytest.raises(DevelopmentRefusalError) as exc_info:
        admit_and_prepare(
            gated, _base_request(gated, "Single", valid_boxes, variant="hsa")
        )
    assert exc_info.value.stage == "admit"
    assert exc_info.value.field == "variant"

    # Non-variant dict key on household (e.g. "box1") is refused as a variant.
    cov_unrequired = deepcopy(loaded.coverage)
    unreq = LoadedDevelopmentYear(
        year=loaded.year,
        graph=loaded.graph,
        manifest=loaded.manifest,
        coverage=cov_unrequired,
        graph_sha256=loaded.graph_sha256,
    )
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        admit_and_prepare(
            unreq, _base_request(unreq, "Single", valid_boxes, variant="box1")
        )
    assert exc_info.value.stage == "admit"
    assert exc_info.value.field == "variant"

    # 2. Valid request matching overridden exclude_true, box1, whole_cents, and count_total passes.
    prepared = admit_and_prepare(
        gated,
        _base_request(
            gated,
            "Single",
            valid_boxes,
            confirmations=saver_confirms,
            exclusions=saver_excludes,
            variant="saver_credit",
            variant_amounts=valid_amounts,
        ),
    )
    assert prepared.filing_status == "Single"

    # 3. Variant exclude_true override rejects base exclusions.
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        admit_and_prepare(
            gated,
            _base_request(
                gated,
                "Single",
                valid_boxes,
                confirmations=saver_confirms,
                variant="saver_credit",
                variant_amounts=valid_amounts,
            ),
        )
    assert exc_info.value.stage == "admit"
    assert exc_info.value.field.startswith("exclusions.")

    # 4. Variant box1 override enforces new bounds [25_000, 100_000].
    for bad_wages in (Decimal("24999.99"), Decimal("100000.01")):
        with pytest.raises(DevelopmentRefusalError) as exc_info:
            admit_and_prepare(
                gated,
                _base_request(
                    gated,
                    "Single",
                    {"primary": {1: bad_wages, 5: Decimal("35000")}},
                    confirmations=saver_confirms,
                    exclusions=saver_excludes,
                    variant="saver_credit",
                    variant_amounts=valid_amounts,
                ),
            )
        assert exc_info.value.stage == "admit"
        assert exc_info.value.field == "box1"

    # 5. Variant whole_cents=True override rejects sub-cent wages even on Single.
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        admit_and_prepare(
            gated,
            _base_request(
                gated,
                "Single",
                {"primary": {1: Decimal("35000.005"), 5: Decimal("35000")}},
                confirmations=saver_confirms,
                exclusions=saver_excludes,
                variant="saver_credit",
                variant_amounts=valid_amounts,
            ),
        )
    assert exc_info.value.stage == "admit"
    assert exc_info.value.field == "w2_boxes.primary.1"

    # 6. count_total rejects below min, above max, non-integer (including over-precise Decimal),
    # and float-overflowing huge int.
    for bad_roth, bad_def, expected_field in [
        (Decimal("0"), Decimal("0"), "count_total"),
        (Decimal("2"), Decimal("2"), "count_total"),
        (Decimal("1.5"), Decimal("0"), "us_form_8880_L1a"),
        (
            Decimal("1.00000000000000000000000000001"),
            Decimal("0"),
            "us_form_8880_L1a",
        ),
        (10**400, Decimal("0"), "variant_amounts.primary.roth_ira"),
    ]:
        with pytest.raises(DevelopmentRefusalError) as exc_info:
            admit_and_prepare(
                gated,
                _base_request(
                    gated,
                    "Single",
                    valid_boxes,
                    confirmations=saver_confirms,
                    exclusions=saver_excludes,
                    variant="saver_credit",
                    variant_amounts={
                        "primary": {
                            "roth_ira": bad_roth,
                            "w2_box12_code_d": bad_def,
                            "prior_distributions_owner_only": Decimal("0"),
                        }
                    },
                ),
            )
        assert exc_info.value.stage == "admit"
        assert exc_info.value.field == expected_field

    # 7. count_total rejects missing/undeclared key in coverage.
    cov_bad_keys = deepcopy(cov)
    single_bad = next(
        h for h in cov_bad_keys["households"] if h["filing_status"] == "Single"
    )
    single_bad["saver_credit"]["count_total"]["keys"] = ["nonexistent_key"]
    bad_keys_loaded = LoadedDevelopmentYear(
        year=loaded.year,
        graph=loaded.graph,
        manifest=loaded.manifest,
        coverage=cov_bad_keys,
        graph_sha256=loaded.graph_sha256,
    )
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        admit_and_prepare(
            bad_keys_loaded,
            _base_request(
                bad_keys_loaded,
                "Single",
                valid_boxes,
                confirmations=saver_confirms,
                exclusions=saver_excludes,
                variant="saver_credit",
                variant_amounts=valid_amounts,
            ),
        )
    assert exc_info.value.stage == "admit"
    assert exc_info.value.field == "count_total"


@pytest.mark.requires_graph
def test_preparation_and_dispatch_refuse_malformed_coverage():
    """Unsupported kind, incomplete input_nodes, and missing require_zero node refuse."""
    loaded = load_development_year(2026)
    req = _base_request(loaded, "Single", {"primary": {1: 50_000, 5: 50_000}})

    bad_kind = deepcopy(loaded.coverage)
    bad_kind["kind"] = "unknown_kind"
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        admit_and_prepare(
            LoadedDevelopmentYear(
                year=loaded.year,
                graph=loaded.graph,
                manifest=loaded.manifest,
                coverage=bad_kind,
                graph_sha256=loaded.graph_sha256,
            ),
            req,
        )
    assert exc_info.value.stage == "admit"
    assert exc_info.value.field == "coverage.kind"

    incomplete_inputs = deepcopy(loaded.coverage)
    incomplete_inputs["excluded_inputs_zero"].pop()
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        admit_and_prepare(
            LoadedDevelopmentYear(
                year=loaded.year,
                graph=loaded.graph,
                manifest=loaded.manifest,
                coverage=incomplete_inputs,
                graph_sha256=loaded.graph_sha256,
            ),
            req,
        )
    assert exc_info.value.stage == "prepare"
    assert exc_info.value.field == "graph.inputs"

    missing_guard = deepcopy(loaded.coverage)
    missing_guard["require_zero"] = ["nonexistent_guard_node"]
    with pytest.raises(DevelopmentRefusalError) as exc_info:
        evaluate_development_return(
            LoadedDevelopmentYear(
                year=loaded.year,
                graph=loaded.graph,
                manifest=loaded.manifest,
                coverage=missing_guard,
                graph_sha256=loaded.graph_sha256,
            ),
            req,
        )
    assert exc_info.value.stage == "evaluate"
    assert exc_info.value.field == "nonexistent_guard_node"


@pytest.mark.parametrize("backend", ["auto", "graph", "ots"])
def test_public_entry_points_still_refuse_2026(backend):
    """Scalar and batch public entry points must still refuse 2026 on all backends."""
    with pytest.raises(ValidationError):
        tenforty.evaluate_return(
            year=2026,
            w2_income=50_000,
            filing_status="Single",
            backend=backend,
        )

    with pytest.raises(tenforty.UnsupportedReturnError):
        tenforty.evaluate_returns(
            year=2026,
            w2_income=[50_000],
            filing_status="Single",
            backend=backend,
        )


def test_decimal_transport_refuses_lost_digits():
    """A decimal amount must survive the native reader's round trip."""
    from tests.development_runner import _parse_amount

    with pytest.raises(DevelopmentRefusalError, match="round-trip") as error:
        _parse_amount(Decimal("40000.00000000000001"), field="box1")
    assert error.value.field == "box1"

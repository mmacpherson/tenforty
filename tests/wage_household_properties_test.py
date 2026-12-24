"""Year-independent property tests for admitted wage households (tenforty-zymk.7).

Exercises structural tax invariants (never expected tax values) through a
year-independent target interface backed by ``tests/development_runner.py``
for development years (currently 2026) and extensible to released years later.

All properties omit ``max_examples`` so they inherit the active Hypothesis
profile (dev / ci / deep / soak).
"""

from __future__ import annotations

import json
from collections.abc import Callable, Mapping
from dataclasses import dataclass
from decimal import Decimal
from functools import lru_cache
from typing import Any

import pytest
from hypothesis import given
from hypothesis import strategies as st

from tests.development_runner import (
    DEVELOPMENT_DIR,
    DevelopmentReturnRequest,
    admit_and_prepare,
    evaluate_development_return,
    load_development_year,
)

DEVELOPMENT_YEARS: tuple[int, ...] = (2026,)


@dataclass(frozen=True)
class WageHouseholdTarget:
    """Year-independent handle to one admitted wage-household filing status."""

    year: int
    filing_status: str
    box1_min_cents: int
    box1_max_cents: int
    box5_min_cents: int
    box5_max_cents: int
    has_spouse: bool
    saver_required_amounts: tuple[tuple[str, str], ...]
    eval_ordinary: Callable[[Mapping[str, Mapping[int, Decimal]]], float]
    eval_saver: Callable[
        [Mapping[str, Mapping[int, Decimal]], Mapping[str, Mapping[str, Decimal]]],
        float,
    ]
    eval_hsa: Callable[
        [Mapping[str, Mapping[int, Decimal]], Mapping[str, Mapping[str, Decimal]]],
        float,
    ]


def _dollars_to_cents(value: int | float) -> int:
    return int(Decimal(str(value)) * Decimal(100))


def _cents_to_decimal(cents: int) -> Decimal:
    return Decimal(cents) / Decimal(100)


@lru_cache(maxsize=8)
def _loaded_development_year(year: int):
    return load_development_year(year)


def _make_development_target(year: int, filing_status: str) -> WageHouseholdTarget:
    loaded = _loaded_development_year(year)
    (policy,) = [
        h for h in loaded.coverage["households"] if h["filing_status"] == filing_status
    ]
    route = policy["required_route"]
    base_confirm = {name: True for name in policy["confirm_true"]}
    base_exclude = {name: True for name in policy["exclude_true"]}
    base_spouse_confirm = {name: True for name in policy["spouse_confirm_true"]}
    box_descriptors = loaded.coverage["box_descriptors"]
    required_owners = {box_descriptors[b]["owner"] for b in policy["required_boxes"]}
    has_spouse = "spouse" in required_owners
    saver_spec: dict[str, Any] | None = policy.get("saver_credit")
    hsa_spec: dict[str, Any] | None = policy.get("hsa")
    saver_required_amounts = (
        tuple(
            sorted(
                (desc["owner"], desc["field"])
                for desc in saver_spec["required_amounts"].values()
            )
        )
        if saver_spec is not None
        else ()
    )

    def eval_ordinary(w2_boxes: Mapping[str, Mapping[int, Decimal]]) -> float:
        req = DevelopmentReturnRequest(
            filing_status=filing_status,
            route=route,
            confirmations=base_confirm,
            exclusions=base_exclude,
            spouse_confirmations=base_spouse_confirm,
            w2_boxes=w2_boxes,
        )
        return evaluate_development_return(loaded, req)

    def eval_saver(
        w2_boxes: Mapping[str, Mapping[int, Decimal]],
        saver_amounts: Mapping[str, Mapping[str, Decimal]],
    ) -> float:
        assert saver_spec is not None
        req = DevelopmentReturnRequest(
            filing_status=filing_status,
            route=route,
            confirmations={name: True for name in saver_spec["confirm_true"]},
            exclusions=base_exclude,
            spouse_confirmations={
                name: True for name in saver_spec["spouse_confirm_true"]
            },
            w2_boxes=w2_boxes,
            variant="saver_credit",
            variant_amounts=saver_amounts,
        )
        return evaluate_development_return(loaded, req)

    def eval_hsa(
        w2_boxes: Mapping[str, Mapping[int, Decimal]],
        hsa_amounts: Mapping[str, Mapping[str, Decimal]],
    ) -> float:
        assert hsa_spec is not None
        req = DevelopmentReturnRequest(
            filing_status=filing_status,
            route=route,
            confirmations={name: True for name in hsa_spec["confirm_true"]},
            exclusions=base_exclude,
            spouse_confirmations={
                name: True for name in hsa_spec["spouse_confirm_true"]
            },
            w2_boxes=w2_boxes,
            variant="hsa",
            variant_amounts=hsa_amounts,
        )
        return evaluate_development_return(loaded, req)

    return WageHouseholdTarget(
        year=year,
        filing_status=filing_status,
        box1_min_cents=_dollars_to_cents(policy["box1"]["total_min_inclusive"]),
        box1_max_cents=_dollars_to_cents(policy["box1"]["total_max_inclusive"]),
        box5_min_cents=_dollars_to_cents(policy["box5"]["total_min_inclusive"]),
        box5_max_cents=_dollars_to_cents(policy["box5"]["total_max_inclusive"]),
        has_spouse=has_spouse,
        saver_required_amounts=saver_required_amounts,
        eval_ordinary=eval_ordinary,
        eval_saver=eval_saver,
        eval_hsa=eval_hsa,
    )


def _classify_coverage_targets(
    year: int,
    coverage: Mapping[str, Any],
) -> tuple[
    list[tuple[int, str]],
    list[tuple[int, str]],
    list[tuple[int, str]],
    list[tuple[int, str]],
    list[tuple[int, str]],
]:
    """Classify base-path household targets, excluding any with ``required_variant``."""
    all_specs: list[tuple[int, str]] = []
    joint_specs: list[tuple[int, str]] = []
    saver_specs: list[tuple[int, str]] = []
    joint_saver_specs: list[tuple[int, str]] = []
    hsa_specs: list[tuple[int, str]] = []

    box_descriptors = coverage["box_descriptors"]
    for household in coverage["households"]:
        if household.get("required_variant") is not None:
            continue
        spec = (year, household["filing_status"])
        owners = {box_descriptors[b]["owner"] for b in household["required_boxes"]}
        is_joint = "spouse" in owners
        has_saver = isinstance(household.get("saver_credit"), dict)
        has_hsa = isinstance(household.get("hsa"), dict)
        all_specs.append(spec)
        if is_joint:
            joint_specs.append(spec)
        if has_saver:
            saver_specs.append(spec)
            if is_joint:
                joint_saver_specs.append(spec)
        if has_hsa:
            hsa_specs.append(spec)

    return all_specs, joint_specs, saver_specs, joint_saver_specs, hsa_specs


def _discover_targets() -> tuple[
    list[tuple[int, str]],
    list[tuple[int, str]],
    list[tuple[int, str]],
    list[tuple[int, str]],
    list[tuple[int, str]],
]:
    """Enumerate (year, filing_status) target lists from manifests without loading Rust."""
    all_specs: list[tuple[int, str]] = []
    joint_specs: list[tuple[int, str]] = []
    saver_specs: list[tuple[int, str]] = []
    joint_saver_specs: list[tuple[int, str]] = []
    hsa_specs: list[tuple[int, str]] = []

    for year in DEVELOPMENT_YEARS:
        manifest = json.loads(
            (DEVELOPMENT_DIR / f"us_tax_graph_{year}.manifest.json").read_bytes()
        )
        a, j, s, js, h = _classify_coverage_targets(year, manifest["coverage"])
        all_specs.extend(a)
        joint_specs.extend(j)
        saver_specs.extend(s)
        joint_saver_specs.extend(js)
        hsa_specs.extend(h)

    return all_specs, joint_specs, saver_specs, joint_saver_specs, hsa_specs


(
    ALL_TARGET_SPECS,
    JOINT_TARGET_SPECS,
    SAVER_TARGET_SPECS,
    JOINT_SAVER_TARGET_SPECS,
    HSA_TARGET_SPECS,
) = _discover_targets()


def _split_positive_cents(
    total_cents: int, data: st.DataObject
) -> tuple[Decimal, Decimal]:
    first = data.draw(st.integers(min_value=1, max_value=total_cents - 1))
    return _cents_to_decimal(first), _cents_to_decimal(total_cents - first)


def _split_nonnegative_cents(
    total_cents: int, data: st.DataObject
) -> tuple[Decimal, Decimal]:
    first = data.draw(st.integers(min_value=0, max_value=total_cents))
    return _cents_to_decimal(first), _cents_to_decimal(total_cents - first)


def _draw_w2_boxes(
    target: WageHouseholdTarget,
    box1_total_cents: int,
    box5_total_cents: int,
    data: st.DataObject,
) -> dict[str, dict[int, Decimal]]:
    if not target.has_spouse:
        return {
            "primary": {
                1: _cents_to_decimal(box1_total_cents),
                5: _cents_to_decimal(box5_total_cents),
            }
        }
    b1_p, b1_s = _split_positive_cents(box1_total_cents, data)
    b5_p, b5_s = _split_nonnegative_cents(box5_total_cents, data)
    return {
        "primary": {1: b1_p, 5: b5_p},
        "spouse": {1: b1_s, 5: b5_s},
    }


def _draw_saver_amounts(
    required_amounts: tuple[tuple[str, str], ...],
    data: st.DataObject,
) -> dict[str, dict[str, Decimal]]:
    """Draw nonnegative whole-cent amounts purely from declared (owner, field) pairs."""
    amount_st = st.integers(min_value=0, max_value=500_000).map(_cents_to_decimal)
    amounts: dict[str, dict[str, Decimal]] = {}
    for owner, field_name in required_amounts:
        amounts.setdefault(owner, {})[field_name] = data.draw(amount_st)
    return amounts


def _swap_primary_spouse_amounts(
    amounts: Mapping[str, Mapping[str, Decimal]],
) -> dict[str, dict[str, Decimal]]:
    swapped: dict[str, dict[str, Decimal]] = {}
    for owner, fields in amounts.items():
        if owner == "primary":
            swapped["spouse"] = dict(fields)
        elif owner == "spouse":
            swapped["primary"] = dict(fields)
        else:
            swapped[owner] = dict(fields)
    return swapped


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    ALL_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in ALL_TARGET_SPECS],
)
@given(data=st.data())
def test_total_tax_nonnegative_and_nondecreasing_in_box1(
    year: int, filing_status: str, data: st.DataObject
):
    """Total tax is nonnegative and nondecreasing in box 1 wages across the admitted range.

    For joint returns, hold the spouse's W-2 fixed and vary only the primary's
    box 1 so the comparison never depends on resplitting float additions.
    """
    target = _make_development_target(year, filing_status)
    box5_cents = data.draw(
        st.integers(min_value=target.box5_min_cents, max_value=target.box5_max_cents)
    )

    if not target.has_spouse:
        c_a = data.draw(
            st.integers(
                min_value=target.box1_min_cents, max_value=target.box1_max_cents
            )
        )
        c_b = data.draw(
            st.integers(
                min_value=target.box1_min_cents, max_value=target.box1_max_cents
            )
        )
        low_b1, high_b1 = (c_a, c_b) if c_a <= c_b else (c_b, c_a)
        b5 = _cents_to_decimal(box5_cents)
        low_boxes = {"primary": {1: _cents_to_decimal(low_b1), 5: b5}}
        high_boxes = {"primary": {1: _cents_to_decimal(high_b1), 5: b5}}
    else:
        spouse_b1 = data.draw(
            st.integers(min_value=1, max_value=target.box1_max_cents - 1)
        )
        primary_min = max(1, target.box1_min_cents - spouse_b1)
        primary_max = target.box1_max_cents - spouse_b1
        p_a = data.draw(st.integers(min_value=primary_min, max_value=primary_max))
        p_b = data.draw(st.integers(min_value=primary_min, max_value=primary_max))
        low_p, high_p = (p_a, p_b) if p_a <= p_b else (p_b, p_a)
        b5_p, b5_s = _split_nonnegative_cents(box5_cents, data)
        spouse_w2 = {1: _cents_to_decimal(spouse_b1), 5: b5_s}
        low_boxes = {
            "primary": {1: _cents_to_decimal(low_p), 5: b5_p},
            "spouse": spouse_w2,
        }
        high_boxes = {
            "primary": {1: _cents_to_decimal(high_p), 5: b5_p},
            "spouse": spouse_w2,
        }

    tax_low = target.eval_ordinary(low_boxes)
    tax_high = target.eval_ordinary(high_boxes)

    assert tax_low >= 0.0
    assert tax_high >= 0.0
    assert tax_high >= tax_low


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    ALL_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in ALL_TARGET_SPECS],
)
@given(data=st.data())
def test_total_tax_unchanged_by_box5_within_admitted_range(
    year: int, filing_status: str, data: st.DataObject
):
    """Total tax is invariant to box 5 within the admitted range (Additional Medicare Tax == 0)."""
    target = _make_development_target(year, filing_status)
    box1_cents = data.draw(
        st.integers(min_value=target.box1_min_cents, max_value=target.box1_max_cents)
    )
    box5_a = data.draw(
        st.integers(min_value=target.box5_min_cents, max_value=target.box5_max_cents)
    )
    box5_b = data.draw(
        st.integers(min_value=target.box5_min_cents, max_value=target.box5_max_cents)
    )

    if not target.has_spouse:
        b1 = _cents_to_decimal(box1_cents)
        boxes_a = {"primary": {1: b1, 5: _cents_to_decimal(box5_a)}}
        boxes_b = {"primary": {1: b1, 5: _cents_to_decimal(box5_b)}}
    else:
        b1_p, b1_s = _split_positive_cents(box1_cents, data)
        b5_pa, b5_sa = _split_nonnegative_cents(box5_a, data)
        b5_pb, b5_sb = _split_nonnegative_cents(box5_b, data)
        boxes_a = {"primary": {1: b1_p, 5: b5_pa}, "spouse": {1: b1_s, 5: b5_sa}}
        boxes_b = {"primary": {1: b1_p, 5: b5_pb}, "spouse": {1: b1_s, 5: b5_sb}}

    assert target.eval_ordinary(boxes_a) == target.eval_ordinary(boxes_b)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    JOINT_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in JOINT_TARGET_SPECS],
)
@given(data=st.data())
def test_joint_total_tax_symmetric_and_total_only(
    year: int, filing_status: str, data: st.DataObject
):
    """Joint total tax is symmetric under spouse W-2 swap and depends only on the totals."""
    target = _make_development_target(year, filing_status)
    box1_total = data.draw(
        st.integers(min_value=target.box1_min_cents, max_value=target.box1_max_cents)
    )
    box5_total = data.draw(
        st.integers(min_value=target.box5_min_cents, max_value=target.box5_max_cents)
    )

    b1_p1, b1_s1 = _split_positive_cents(box1_total, data)
    b5_p1, b5_s1 = _split_nonnegative_cents(box5_total, data)
    b1_p2, b1_s2 = _split_positive_cents(box1_total, data)
    b5_p2, b5_s2 = _split_nonnegative_cents(box5_total, data)

    orig = {"primary": {1: b1_p1, 5: b5_p1}, "spouse": {1: b1_s1, 5: b5_s1}}
    swapped = {"primary": {1: b1_s1, 5: b5_s1}, "spouse": {1: b1_p1, 5: b5_p1}}
    resplit = {"primary": {1: b1_p2, 5: b5_p2}, "spouse": {1: b1_s2, 5: b5_s2}}

    tax_orig = target.eval_ordinary(orig)
    tax_swapped = target.eval_ordinary(swapped)
    tax_resplit = target.eval_ordinary(resplit)

    assert tax_swapped == tax_orig
    assert tax_resplit == pytest.approx(tax_orig, abs=1e-8, rel=0)


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    JOINT_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in JOINT_TARGET_SPECS],
)
def test_joint_worksheet_resplits_with_float_sum_drift_match_exactly(
    year: int, filing_status: str
):
    """Equal joint totals in the Tax Computation Worksheet range match exactly across splits.

    Even when raw IEEE 754 ``float(b1) + float(b2)`` differs by 1 ULP across
    two splits of the same whole-cent total, ``WageForms2026`` restores the
    exact cent sum ``round((x + y) * 100) * 0.01`` so total tax is bit-identical.
    """
    target = _make_development_target(year, filing_status)
    start = max(target.box1_min_cents, 13_500_000)
    end = min(target.box1_max_cents, start + 2_000)
    checked_drift_cases = 0

    for total_cents in range(start, end):
        b1, b2 = _cents_to_decimal(10), _cents_to_decimal(total_cents - 10)
        c1 = _cents_to_decimal(total_cents // 3)
        c2 = _cents_to_decimal(total_cents - total_cents // 3)
        if float(b1) + float(b2) == float(c1) + float(c2):
            continue
        checked_drift_cases += 1
        t1 = target.eval_ordinary({"primary": {1: b1, 5: b1}, "spouse": {1: b2, 5: b2}})
        t2 = target.eval_ordinary({"primary": {1: c1, 5: c1}, "spouse": {1: c2, 5: c2}})
        assert t1 == t2, (total_cents, b1, b2, c1, c2)

    assert checked_drift_cases > 0


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    SAVER_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in SAVER_TARGET_SPECS],
)
@given(data=st.data())
def test_saver_credit_never_increases_tax_and_tax_never_negative(
    year: int, filing_status: str, data: st.DataObject
):
    """Form 8880 saver_credit never increases total tax relative to ordinary and stays >= 0."""
    target = _make_development_target(year, filing_status)

    lower_cap = min(target.box1_max_cents, target.box1_min_cents + 6_500_000)
    box1_cents = data.draw(
        st.one_of(
            st.integers(min_value=target.box1_min_cents, max_value=lower_cap),
            st.integers(
                min_value=target.box1_min_cents, max_value=target.box1_max_cents
            ),
        )
    )
    box5_cents = data.draw(
        st.integers(min_value=target.box5_min_cents, max_value=target.box5_max_cents)
    )
    boxes = _draw_w2_boxes(target, box1_cents, box5_cents, data)
    saver_amounts = _draw_saver_amounts(target.saver_required_amounts, data)

    tax_ordinary = target.eval_ordinary(boxes)
    tax_saver = target.eval_saver(boxes, saver_amounts)

    assert tax_ordinary >= 0.0
    assert tax_saver >= 0.0
    assert tax_saver <= tax_ordinary


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    JOINT_SAVER_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in JOINT_SAVER_TARGET_SPECS],
)
@given(data=st.data())
def test_saver_credit_joint_symmetric_under_spouse_swap(
    year: int, filing_status: str, data: st.DataObject
):
    """Swapping primary and spouse W-2 and saver inputs leaves joint total tax unchanged."""
    target = _make_development_target(year, filing_status)

    lower_cap = min(target.box1_max_cents, target.box1_min_cents + 6_500_000)
    box1_cents = data.draw(
        st.integers(min_value=target.box1_min_cents, max_value=lower_cap)
    )
    box5_cents = data.draw(
        st.integers(min_value=target.box5_min_cents, max_value=target.box5_max_cents)
    )
    boxes = _draw_w2_boxes(target, box1_cents, box5_cents, data)
    saver_amounts = _draw_saver_amounts(target.saver_required_amounts, data)

    swapped_boxes = {"primary": boxes["spouse"], "spouse": boxes["primary"]}
    swapped_saver = _swap_primary_spouse_amounts(saver_amounts)

    assert target.eval_saver(swapped_boxes, swapped_saver) == target.eval_saver(
        boxes, saver_amounts
    )


# Conservative contribution ceiling strictly below the $4,400 self-only floor
# so generated HSA requests stay valid without hard-coding year-specific caps.
_SAFE_HSA_CAP_CENTS = 439_900


def _draw_valid_hsa_inputs(
    target: WageHouseholdTarget,
    data: st.DataObject,
) -> tuple[dict[str, dict[int, Decimal]], dict[str, dict[str, Decimal]]]:
    """Construct valid-by-construction W-2 and Form 8889 inputs (zero refusals)."""
    family_a = data.draw(st.integers(min_value=0, max_value=1))
    older_a = data.draw(st.integers(min_value=0, max_value=1))

    if not target.has_spouse:
        total_a = data.draw(st.integers(min_value=0, max_value=_SAFE_HSA_CAP_CENTS))
        code_w_a = data.draw(st.integers(min_value=0, max_value=total_a))
        direct_a = total_a - code_w_a
        hsa_amounts: dict[str, dict[str, Decimal]] = {
            "primary": {
                "family_coverage": Decimal(family_a),
                "age_55_or_older": Decimal(older_a),
                "direct": _cents_to_decimal(direct_a),
                "w2_box12_code_w": _cents_to_decimal(code_w_a),
            }
        }
        max_deduction_cents = direct_a
    else:
        two_hsas = data.draw(st.integers(min_value=0, max_value=1))
        raw_family_b = data.draw(st.integers(min_value=0, max_value=1))
        raw_older_b = data.draw(st.integers(min_value=0, max_value=1))
        raw_share = data.draw(st.integers(min_value=0, max_value=_SAFE_HSA_CAP_CENTS))

        if two_hsas == 0:
            family_b = 0
            older_b = 0
            share = 0
            cap_a = _SAFE_HSA_CAP_CENTS
            cap_b = 0
        elif family_a == 1 or raw_family_b == 1:
            family_b = raw_family_b
            older_b = raw_older_b
            share = raw_share
            cap_a = share
            cap_b = _SAFE_HSA_CAP_CENTS - share
        else:
            family_b = 0
            older_b = raw_older_b
            share = 0
            cap_a = _SAFE_HSA_CAP_CENTS
            cap_b = _SAFE_HSA_CAP_CENTS

        total_a = data.draw(st.integers(min_value=0, max_value=cap_a))
        code_w_a = data.draw(st.integers(min_value=0, max_value=total_a))
        direct_a = total_a - code_w_a
        total_b = data.draw(st.integers(min_value=0, max_value=cap_b))
        code_w_b = data.draw(st.integers(min_value=0, max_value=total_b))
        direct_b = total_b - code_w_b

        hsa_amounts = {
            "primary": {
                "family_coverage": Decimal(family_a),
                "age_55_or_older": Decimal(older_a),
                "direct": _cents_to_decimal(direct_a),
                "w2_box12_code_w": _cents_to_decimal(code_w_a),
            },
            "spouse": {
                "family_coverage": Decimal(family_b),
                "age_55_or_older": Decimal(older_b),
                "direct": _cents_to_decimal(direct_b),
                "w2_box12_code_w": _cents_to_decimal(code_w_b),
            },
            "both": {
                "two_hsas": Decimal(two_hsas),
                "primary_family_allocation": _cents_to_decimal(share),
            },
        }
        max_deduction_cents = direct_a + direct_b

    # Keep AGI = box1 - deduction at or above box1_min_cents so LowAGI stays zero.
    box1_cents = data.draw(
        st.integers(
            min_value=target.box1_min_cents + max_deduction_cents,
            max_value=target.box1_max_cents,
        )
    )
    box5_cents = data.draw(
        st.integers(min_value=target.box5_min_cents, max_value=target.box5_max_cents)
    )
    boxes = _draw_w2_boxes(target, box1_cents, box5_cents, data)
    return boxes, hsa_amounts


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    HSA_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in HSA_TARGET_SPECS],
)
@given(data=st.data())
def test_hsa_deduction_never_increases_tax_and_tax_never_negative(
    year: int, filing_status: str, data: st.DataObject
):
    """The Form 8889 HSA deduction never increases total tax and total tax stays >= 0."""
    target = _make_development_target(year, filing_status)
    boxes, hsa_amounts = _draw_valid_hsa_inputs(target, data)

    tax_ordinary = target.eval_ordinary(boxes)
    tax_hsa = target.eval_hsa(boxes, hsa_amounts)

    assert tax_ordinary >= 0.0
    assert tax_hsa >= 0.0
    assert tax_hsa <= tax_ordinary


def test_discover_targets_excludes_households_with_required_variant():
    """Households declaring required_variant are excluded from base-only property lists."""
    manifest = json.loads(
        (DEVELOPMENT_DIR / "us_tax_graph_2026.manifest.json").read_bytes()
    )
    coverage = json.loads(json.dumps(manifest["coverage"]))
    single_copy = json.loads(json.dumps(coverage["households"][0]))
    single_copy["filing_status"] = "Head_of_House"
    single_copy["required_variant"] = "dependents"
    coverage["households"].append(single_copy)

    all_s, joint_s, saver_s, joint_saver_s, hsa_s = _classify_coverage_targets(
        2026, coverage
    )
    for bucket in (all_s, joint_s, saver_s, joint_saver_s, hsa_s):
        assert (2026, "Head_of_House") not in bucket
    assert all_s == [(2026, "Single"), (2026, "Married/Joint"), (2026, "Married/Sep")]
    assert hsa_s == [(2026, "Single"), (2026, "Married/Joint")]


@dataclass(frozen=True)
class DependentsHouseholdTarget:
    """Year-independent handle to one household declaring the ``dependents`` variant."""

    year: int
    filing_status: str
    box1_min_cents: int
    box1_max_cents: int
    box5_min_cents: int
    box5_max_cents: int
    has_spouse: bool
    count_min: int
    count_max: int
    children_only: bool
    eval_dependents: Callable[
        [Mapping[str, Mapping[int, Decimal]], int, int],
        tuple[float, float],
    ]


@lru_cache(maxsize=16)
def _unique_graph_node(year: int, prefix: str) -> str:
    """Find a graph node by exact name or ``<prefix>_`` prefix; fail if not unique."""
    raw = json.loads((DEVELOPMENT_DIR / f"us_tax_graph_{year}.json").read_bytes())
    matches = sorted(
        {
            node["name"]
            for node in raw["nodes"].values()
            if isinstance(node.get("name"), str)
            and (node["name"] == prefix or node["name"].startswith(prefix + "_"))
        }
    )
    if len(matches) != 1:
        raise AssertionError(
            f"Expected exactly 1 node matching {prefix!r} in {year} graph, "
            f"found {matches}"
        )
    return matches[0]


def _line18_node_name(year: int) -> str:
    return _unique_graph_node(year, "us_1040_L18")


def _schedule3_line8_node_name(year: int) -> str:
    return _unique_graph_node(year, "us_schedule_3_L8")


def _runtime_filing_status(filing_status: str) -> Any:
    from tenforty.graphlib import FilingStatus

    mapping = {
        "Single": FilingStatus.single,
        "Married/Joint": FilingStatus.married_joint,
        "Married/Sep": FilingStatus.married_separate,
        "Head_of_House": FilingStatus.head_of_household,
        "Widow(er)": FilingStatus.qualifying_widow,
    }
    return mapping[filing_status]()


def _discover_dependents_targets() -> tuple[
    list[tuple[int, str]], list[tuple[int, str]]
]:
    """Enumerate all households declaring ``dependents`` (including required_variant statuses)."""
    all_specs: list[tuple[int, str]] = []
    joint_specs: list[tuple[int, str]] = []
    for year in DEVELOPMENT_YEARS:
        manifest = json.loads(
            (DEVELOPMENT_DIR / f"us_tax_graph_{year}.manifest.json").read_bytes()
        )
        box_descriptors = manifest["coverage"]["box_descriptors"]
        for household in manifest["coverage"]["households"]:
            if not isinstance(household.get("dependents"), dict):
                continue
            spec = (year, household["filing_status"])
            owners = {box_descriptors[b]["owner"] for b in household["required_boxes"]}
            all_specs.append(spec)
            if "spouse" in owners:
                joint_specs.append(spec)
    return all_specs, joint_specs


DEPENDENTS_TARGET_SPECS, JOINT_DEPENDENTS_TARGET_SPECS = _discover_dependents_targets()


def _make_dependents_target(year: int, filing_status: str) -> DependentsHouseholdTarget:
    from tenforty.graphlib import Runtime

    loaded = _loaded_development_year(year)
    (policy,) = [
        h for h in loaded.coverage["households"] if h["filing_status"] == filing_status
    ]
    dep_spec: dict[str, Any] = policy["dependents"]
    route = policy["required_route"]
    confirm = {name: True for name in dep_spec["confirm_true"]}
    exclude = {
        name: True for name in dep_spec.get("exclude_true", policy["exclude_true"])
    }
    spouse_confirm = {
        name: True
        for name in dep_spec.get("spouse_confirm_true", policy["spouse_confirm_true"])
    }
    box_descriptors = loaded.coverage["box_descriptors"]
    required_owners = {box_descriptors[b]["owner"] for b in policy["required_boxes"]}
    has_spouse = "spouse" in required_owners
    box1_bounds = dep_spec.get("box1", policy["box1"])
    box5_bounds = policy["box5"]
    count_rule = dep_spec["count_total"]
    line18_node = _line18_node_name(year)
    runtime_status = _runtime_filing_status(filing_status)

    def _build_req(
        w2_boxes: Mapping[str, Mapping[int, Decimal]],
        qc: int,
        od: int,
        supplied_limit: Decimal,
    ) -> DevelopmentReturnRequest:
        return DevelopmentReturnRequest(
            filing_status=filing_status,
            route=route,
            confirmations=confirm,
            exclusions=exclude,
            spouse_confirmations=spouse_confirm,
            w2_boxes=w2_boxes,
            variant="dependents",
            variant_amounts={
                "return": {
                    "qualifying_children": Decimal(qc),
                    "other_dependents": Decimal(od),
                    "supplied_limit": supplied_limit,
                }
            },
        )

    def eval_dependents(
        w2_boxes: Mapping[str, Mapping[int, Decimal]],
        qc: int,
        od: int,
    ) -> tuple[float, float]:
        # Probe with limit=0 to read Form 1040 line 18 directly from the graph
        # (line 18 is upstream of Form 8812 line 13 and Schedule 3 line 8).
        # Pass Decimal(repr(line_18)) into evaluate_development_return; the
        # graph canonicalises line 18 to four decimals before checking the
        # us_form_8812_Mismatch guard.
        probe_prepared = admit_and_prepare(
            loaded, _build_req(w2_boxes, qc, od, Decimal(0))
        )
        runtime = Runtime(loaded.graph, runtime_status)
        for node_name, value in probe_prepared.node_inputs.items():
            runtime.set(node_name, value)
        line_18 = float(runtime.eval(line18_node))
        # The graph canonicalises Form 1040 line 18 to four decimal places
        # (round(available * 10000) / 10000) before comparing supplied_limit
        # in us_form_8812_Mismatch; match that canonical decimal via repr.
        canonical_limit = Decimal(repr(round(line_18, 4)))
        real_req = _build_req(w2_boxes, qc, od, canonical_limit)
        total_tax = evaluate_development_return(loaded, real_req)
        return line_18, total_tax

    return DependentsHouseholdTarget(
        year=year,
        filing_status=filing_status,
        box1_min_cents=_dollars_to_cents(box1_bounds["total_min_inclusive"]),
        box1_max_cents=_dollars_to_cents(box1_bounds["total_max_inclusive"]),
        box5_min_cents=_dollars_to_cents(box5_bounds["total_min_inclusive"]),
        box5_max_cents=_dollars_to_cents(box5_bounds["total_max_inclusive"]),
        has_spouse=has_spouse,
        count_min=int(count_rule["min"]),
        count_max=int(count_rule["max"]),
        children_only=dep_spec["required_amounts"]["us_form_8812_L6"].get(
            "require_zero", False
        ),
        eval_dependents=eval_dependents,
    )


def _draw_dependents_w2_boxes(
    target: DependentsHouseholdTarget,
    data: st.DataObject,
) -> dict[str, dict[int, Decimal]]:
    box1_cents = data.draw(
        st.integers(min_value=target.box1_min_cents, max_value=target.box1_max_cents)
    )
    box5_cents = data.draw(
        st.integers(min_value=target.box5_min_cents, max_value=target.box5_max_cents)
    )
    if not target.has_spouse:
        return {
            "primary": {
                1: _cents_to_decimal(box1_cents),
                5: _cents_to_decimal(box5_cents),
            }
        }
    b1_p, b1_s = _split_positive_cents(box1_cents, data)
    b5_p, b5_s = _split_nonnegative_cents(box5_cents, data)
    return {
        "primary": {1: b1_p, 5: b5_p},
        "spouse": {1: b1_s, 5: b5_s},
    }


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    DEPENDENTS_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in DEPENDENTS_TARGET_SPECS],
)
@given(data=st.data())
def test_dependents_credit_never_increases_tax_and_tax_never_negative(
    year: int, filing_status: str, data: st.DataObject
):
    """Schedule 8812 dependent credits never increase total tax above line 18 and stay >= 0."""
    target = _make_dependents_target(year, filing_status)
    boxes = _draw_dependents_w2_boxes(target, data)
    total_deps = data.draw(
        st.integers(min_value=target.count_min, max_value=target.count_max)
    )
    qc = (
        total_deps
        if target.children_only
        else data.draw(st.integers(min_value=0, max_value=total_deps))
    )
    od = total_deps - qc

    line_18, tax = target.eval_dependents(boxes, qc, od)

    assert line_18 >= 0.0
    assert tax >= 0.0
    assert tax <= line_18


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    DEPENDENTS_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in DEPENDENTS_TARGET_SPECS],
)
@given(data=st.data())
def test_dependents_tax_nonincreasing_across_dependent_moves(
    year: int, filing_status: str, data: st.DataObject
):
    """Holding wages fixed, adding or upgrading a dependent within manifest bounds never raises tax.

    Checks all three moves separately:
    1. Add a qualifying child: (qc, od) -> (qc + 1, od)
    2. Add an other dependent: (qc, od) -> (qc, od + 1)
    3. Convert an other dependent to a qualifying child: (qc, od) -> (qc + 1, od - 1)
    """
    target = _make_dependents_target(year, filing_status)
    boxes = _draw_dependents_w2_boxes(target, data)

    # Moves 1 & 2: add a qualifying child or add an other dependent.
    base_total = data.draw(
        st.integers(min_value=target.count_min, max_value=target.count_max - 1)
    )
    qc_base = (
        base_total
        if target.children_only
        else data.draw(st.integers(min_value=0, max_value=base_total))
    )
    od_base = base_total - qc_base

    _, tax_base = target.eval_dependents(boxes, qc_base, od_base)
    _, tax_add_qc = target.eval_dependents(boxes, qc_base + 1, od_base)
    assert tax_add_qc <= tax_base
    if target.children_only:
        return
    _, tax_add_od = target.eval_dependents(boxes, qc_base, od_base + 1)
    assert tax_add_od <= tax_base

    # Move 3: convert an other dependent to a qualifying child.
    conv_total = data.draw(
        st.integers(min_value=target.count_min, max_value=target.count_max)
    )
    od_conv = data.draw(st.integers(min_value=1, max_value=conv_total))
    qc_conv = conv_total - od_conv

    _, tax_before_conv = target.eval_dependents(boxes, qc_conv, od_conv)
    _, tax_after_conv = target.eval_dependents(boxes, qc_conv + 1, od_conv - 1)
    assert tax_after_conv <= tax_before_conv


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    JOINT_DEPENDENTS_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in JOINT_DEPENDENTS_TARGET_SPECS],
)
@given(data=st.data())
def test_dependents_joint_symmetric_under_spouse_swap(
    year: int, filing_status: str, data: st.DataObject
):
    """Swapping primary and spouse W-2 boxes on Married/Joint dependents leaves total tax unchanged."""
    target = _make_dependents_target(year, filing_status)
    boxes = _draw_dependents_w2_boxes(target, data)
    total_deps = data.draw(
        st.integers(min_value=target.count_min, max_value=target.count_max)
    )
    qc = (
        total_deps
        if target.children_only
        else data.draw(st.integers(min_value=0, max_value=total_deps))
    )
    od = total_deps - qc

    swapped = {"primary": boxes["spouse"], "spouse": boxes["primary"]}
    line18_orig, tax_orig = target.eval_dependents(boxes, qc, od)
    line18_swap, tax_swap = target.eval_dependents(swapped, qc, od)

    assert line18_swap == line18_orig
    assert tax_swap == tax_orig


@dataclass(frozen=True)
class CareHouseholdTarget:
    """Year-independent handle to one household declaring the ``care`` variant."""

    year: int
    filing_status: str
    box1_min_cents: int
    box1_max_cents: int
    box5_min_cents: int
    box5_max_cents: int
    has_spouse: bool
    count_min: int
    count_max: int
    eval_care: Callable[
        [Mapping[str, Mapping[int, Decimal]], int, int, Decimal],
        float,
    ]


def _discover_care_targets() -> tuple[list[tuple[int, str]], list[tuple[int, str]]]:
    """Enumerate all households declaring ``care`` (including required_variant statuses)."""
    all_specs: list[tuple[int, str]] = []
    joint_specs: list[tuple[int, str]] = []
    for year in DEVELOPMENT_YEARS:
        manifest = json.loads(
            (DEVELOPMENT_DIR / f"us_tax_graph_{year}.manifest.json").read_bytes()
        )
        box_descriptors = manifest["coverage"]["box_descriptors"]
        for household in manifest["coverage"]["households"]:
            if not isinstance(household.get("care"), dict):
                continue
            spec = (year, household["filing_status"])
            owners = {box_descriptors[b]["owner"] for b in household["required_boxes"]}
            all_specs.append(spec)
            if "spouse" in owners:
                joint_specs.append(spec)
    return all_specs, joint_specs


CARE_TARGET_SPECS, JOINT_CARE_TARGET_SPECS = _discover_care_targets()


def _make_care_target(year: int, filing_status: str) -> CareHouseholdTarget:
    from tenforty.graphlib import Runtime

    loaded = _loaded_development_year(year)
    (policy,) = [
        h for h in loaded.coverage["households"] if h["filing_status"] == filing_status
    ]
    care_spec: dict[str, Any] = policy["care"]
    route = policy["required_route"]
    confirm = {name: True for name in care_spec["confirm_true"]}
    exclude = {
        name: True for name in care_spec.get("exclude_true", policy["exclude_true"])
    }
    spouse_confirm = {
        name: True
        for name in care_spec.get("spouse_confirm_true", policy["spouse_confirm_true"])
    }
    box_descriptors = loaded.coverage["box_descriptors"]
    required_owners = {box_descriptors[b]["owner"] for b in policy["required_boxes"]}
    has_spouse = "spouse" in required_owners
    box1_bounds = care_spec.get("box1", policy["box1"])
    box5_bounds = policy["box5"]
    count_rule = care_spec["count_total"]
    required_amounts = care_spec["required_amounts"]
    zero_fields = [
        (desc["owner"], desc["field"])
        for desc in required_amounts.values()
        if desc.get("require_zero") is True
    ]
    line18_node = _line18_node_name(year)
    s3_l8_node = _schedule3_line8_node_name(year)
    runtime_status = _runtime_filing_status(filing_status)

    def _build_req(
        w2_boxes: Mapping[str, Mapping[int, Decimal]],
        qc: int,
        persons: int,
        expenses: Decimal,
        supplied_limit: Decimal,
    ) -> DevelopmentReturnRequest:
        amounts: dict[str, dict[str, Decimal]] = {}
        for owner, field_name in zero_fields:
            amounts.setdefault(owner, {})[field_name] = Decimal(0)
        return_fields = amounts.setdefault("return", {})
        return_fields["qualifying_children"] = Decimal(qc)
        return_fields["qualifying_persons"] = Decimal(persons)
        return_fields["qualified_expenses"] = expenses
        return_fields["supplied_limit"] = supplied_limit
        return DevelopmentReturnRequest(
            filing_status=filing_status,
            route=route,
            confirmations=confirm,
            exclusions=exclude,
            spouse_confirmations=spouse_confirm,
            w2_boxes=w2_boxes,
            variant="care",
            variant_amounts=amounts,
        )

    def eval_care(
        w2_boxes: Mapping[str, Mapping[int, Decimal]],
        qc: int,
        persons: int,
        expenses: Decimal,
    ) -> float:
        # Probe with limit=0 to read both Form 1040 line 18 and Schedule 3 line 8
        # directly from the graph (the care credit does not depend on line 13).
        # Canonicalise max(0, line_18 - s3_l8) to four decimals via repr to match
        # USForm8812_2026's us_form_8812_Mismatch guard.
        probe_prepared = admit_and_prepare(
            loaded, _build_req(w2_boxes, qc, persons, expenses, Decimal(0))
        )
        runtime = Runtime(loaded.graph, runtime_status)
        for node_name, value in probe_prepared.node_inputs.items():
            runtime.set(node_name, value)
        line_18 = float(runtime.eval(line18_node))
        s3_l8 = float(runtime.eval(s3_l8_node))
        available = max(0.0, line_18 - s3_l8)
        canonical_limit = Decimal(repr(round(available, 4)))
        real_req = _build_req(w2_boxes, qc, persons, expenses, canonical_limit)
        return evaluate_development_return(loaded, real_req)

    return CareHouseholdTarget(
        year=year,
        filing_status=filing_status,
        box1_min_cents=_dollars_to_cents(box1_bounds["total_min_inclusive"]),
        box1_max_cents=_dollars_to_cents(box1_bounds["total_max_inclusive"]),
        box5_min_cents=_dollars_to_cents(box5_bounds["total_min_inclusive"]),
        box5_max_cents=_dollars_to_cents(box5_bounds["total_max_inclusive"]),
        has_spouse=has_spouse,
        count_min=int(count_rule["min"]),
        count_max=int(count_rule["max"]),
        eval_care=eval_care,
    )


def _draw_care_w2_boxes(
    target: CareHouseholdTarget,
    data: st.DataObject,
) -> dict[str, dict[int, Decimal]]:
    box1_cents = data.draw(
        st.integers(min_value=target.box1_min_cents, max_value=target.box1_max_cents)
    )
    box5_cents = data.draw(
        st.integers(min_value=target.box5_min_cents, max_value=target.box5_max_cents)
    )
    if not target.has_spouse:
        return {
            "primary": {
                1: _cents_to_decimal(box1_cents),
                5: _cents_to_decimal(box5_cents),
            }
        }
    b1_p, b1_s = _split_positive_cents(box1_cents, data)
    b5_p, b5_s = _split_nonnegative_cents(box5_cents, data)
    return {
        "primary": {1: b1_p, 5: b5_p},
        "spouse": {1: b1_s, 5: b5_s},
    }


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    CARE_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in CARE_TARGET_SPECS],
)
@given(data=st.data())
def test_care_credit_never_increases_tax_vs_dependents_and_tax_never_negative(
    year: int, filing_status: str, data: st.DataObject
):
    """Care credit never increases total tax relative to dependents and total tax stays >= 0."""
    care_target = _make_care_target(year, filing_status)
    dep_target = _make_dependents_target(year, filing_status)
    boxes = _draw_care_w2_boxes(care_target, data)
    qc = data.draw(
        st.integers(min_value=care_target.count_min, max_value=care_target.count_max)
    )
    persons = data.draw(st.integers(min_value=1, max_value=qc))
    expenses = _cents_to_decimal(
        data.draw(st.integers(min_value=1, max_value=1_000_000))
    )

    tax_care = care_target.eval_care(boxes, qc, persons, expenses)
    _, tax_dep = dep_target.eval_dependents(boxes, qc, 0)

    assert tax_care >= 0.0
    assert tax_dep >= 0.0
    assert tax_care <= tax_dep


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    CARE_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in CARE_TARGET_SPECS],
)
@given(data=st.data())
def test_care_raising_qualified_expenses_never_increases_tax(
    year: int, filing_status: str, data: st.DataObject
):
    """Holding wages and counts fixed, higher qualified care expenses never raise total tax."""
    care_target = _make_care_target(year, filing_status)
    boxes = _draw_care_w2_boxes(care_target, data)
    qc = data.draw(
        st.integers(min_value=care_target.count_min, max_value=care_target.count_max)
    )
    persons = data.draw(st.integers(min_value=1, max_value=qc))
    e_a = data.draw(st.integers(min_value=1, max_value=1_000_000))
    e_b = data.draw(st.integers(min_value=1, max_value=1_000_000))
    low_e, high_e = (e_a, e_b) if e_a <= e_b else (e_b, e_a)

    tax_low = care_target.eval_care(boxes, qc, persons, _cents_to_decimal(low_e))
    tax_high = care_target.eval_care(boxes, qc, persons, _cents_to_decimal(high_e))

    assert tax_high <= tax_low


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    JOINT_CARE_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in JOINT_CARE_TARGET_SPECS],
)
@given(data=st.data())
def test_care_joint_symmetric_under_spouse_swap(
    year: int, filing_status: str, data: st.DataObject
):
    """Swapping primary and spouse W-2 boxes on Married/Joint care leaves total tax unchanged."""
    care_target = _make_care_target(year, filing_status)
    boxes = _draw_care_w2_boxes(care_target, data)
    qc = data.draw(
        st.integers(min_value=care_target.count_min, max_value=care_target.count_max)
    )
    persons = data.draw(st.integers(min_value=1, max_value=qc))
    expenses = _cents_to_decimal(
        data.draw(st.integers(min_value=1, max_value=1_000_000))
    )

    swapped = {"primary": boxes["spouse"], "spouse": boxes["primary"]}
    assert care_target.eval_care(swapped, qc, persons, expenses) == (
        care_target.eval_care(boxes, qc, persons, expenses)
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("expenses", ["2621.45", "2791.24"])
def test_joint_care_fully_offset_is_exact_zero(expenses):
    """Regression for a fully used child credit limit after fractional care credit."""
    target = _make_care_target(2026, "Married/Joint")
    boxes = {
        "primary": {1: Decimal("2621.45"), 5: Decimal(0)},
        "spouse": {1: Decimal("67622.55"), 5: Decimal(0)},
    }
    assert target.eval_care(boxes, 2, 1, Decimal(expenses)) == 0.0

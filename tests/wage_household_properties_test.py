"""Year-independent property tests for admitted wage households (tenforty-zymk.7).

Exercises structural tax invariants (never expected tax values) through a
year-independent target interface backed by ``tests/development_runner.py``
for development years (currently 2026) and extensible to released years later.

All properties omit ``max_examples`` so they inherit the active Hypothesis
profile (dev / ci / deep / soak).
"""

from __future__ import annotations

from collections.abc import Callable, Mapping
from dataclasses import dataclass
from decimal import Decimal
from functools import lru_cache
from typing import Any

import pytest
from hypothesis import given
from hypothesis import strategies as st

from tests.development_runner import (
    DevelopmentReturnRequest,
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
    has_saver_credit: bool
    eval_ordinary: Callable[[Mapping[str, Mapping[int, Decimal]]], float]
    eval_saver: Callable[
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

    return WageHouseholdTarget(
        year=year,
        filing_status=filing_status,
        box1_min_cents=_dollars_to_cents(policy["box1"]["total_min_inclusive"]),
        box1_max_cents=_dollars_to_cents(policy["box1"]["total_max_inclusive"]),
        box5_min_cents=_dollars_to_cents(policy["box5"]["total_min_inclusive"]),
        box5_max_cents=_dollars_to_cents(policy["box5"]["total_max_inclusive"]),
        has_spouse=has_spouse,
        has_saver_credit=saver_spec is not None,
        eval_ordinary=eval_ordinary,
        eval_saver=eval_saver,
    )


def _target_specs() -> list[tuple[int, str]]:
    """Enumerate (year, filing_status) targets without loading Rust graphs at collection."""
    import json

    from tests.development_runner import DEVELOPMENT_DIR

    specs: list[tuple[int, str]] = []
    for year in DEVELOPMENT_YEARS:
        manifest = json.loads(
            (DEVELOPMENT_DIR / f"us_tax_graph_{year}.manifest.json").read_bytes()
        )
        for household in manifest["coverage"]["households"]:
            specs.append((year, household["filing_status"]))
    return specs


ALL_TARGET_SPECS = _target_specs()
JOINT_TARGET_SPECS = [spec for spec in ALL_TARGET_SPECS if spec[1] == "Married/Joint"]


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
    has_spouse: bool, data: st.DataObject
) -> dict[str, dict[str, Decimal]]:
    amount_st = st.integers(min_value=0, max_value=500_000).map(_cents_to_decimal)
    amounts: dict[str, dict[str, Decimal]] = {
        "primary": {
            "roth_ira": data.draw(amount_st),
            "w2_box12_code_d": data.draw(amount_st),
            "prior_distributions_owner_only": data.draw(amount_st),
        }
    }
    if has_spouse:
        amounts["spouse"] = {
            "roth_ira": data.draw(amount_st),
            "w2_box12_code_d": data.draw(amount_st),
            "prior_distributions_owner_only": data.draw(amount_st),
        }
        amounts["both"] = {
            "prior_distributions_joint_years": data.draw(amount_st),
        }
    return amounts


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
    """Total tax is nonnegative and nondecreasing in box 1 wages across the admitted range."""
    target = _make_development_target(year, filing_status)
    c_a = data.draw(
        st.integers(min_value=target.box1_min_cents, max_value=target.box1_max_cents)
    )
    c_b = data.draw(
        st.integers(min_value=target.box1_min_cents, max_value=target.box1_max_cents)
    )
    low_b1, high_b1 = (c_a, c_b) if c_a <= c_b else (c_b, c_a)
    box5_cents = data.draw(
        st.integers(min_value=target.box5_min_cents, max_value=target.box5_max_cents)
    )

    low_boxes = _draw_w2_boxes(target, low_b1, box5_cents, data)
    high_boxes = _draw_w2_boxes(target, high_b1, box5_cents, data)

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
    ALL_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in ALL_TARGET_SPECS],
)
@given(data=st.data())
def test_saver_credit_never_increases_tax_and_tax_never_negative(
    year: int, filing_status: str, data: st.DataObject
):
    """Form 8880 saver_credit never increases total tax relative to ordinary and stays >= 0."""
    target = _make_development_target(year, filing_status)
    assert target.has_saver_credit

    # Sample both the full admitted box 1 range and the lower half where
    # Form 8880 credit brackets are active.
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
    saver_amounts = _draw_saver_amounts(target.has_spouse, data)

    tax_ordinary = target.eval_ordinary(boxes)
    tax_saver = target.eval_saver(boxes, saver_amounts)

    assert tax_ordinary >= 0.0
    assert tax_saver >= 0.0
    assert tax_saver <= tax_ordinary


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("year", "filing_status"),
    JOINT_TARGET_SPECS,
    ids=[f"{y}-{s}" for y, s in JOINT_TARGET_SPECS],
)
@given(data=st.data())
def test_saver_credit_joint_symmetric_under_spouse_swap(
    year: int, filing_status: str, data: st.DataObject
):
    """Swapping primary and spouse W-2 and saver inputs leaves joint total tax unchanged."""
    target = _make_development_target(year, filing_status)
    assert target.has_saver_credit

    lower_cap = min(target.box1_max_cents, target.box1_min_cents + 6_500_000)
    box1_cents = data.draw(
        st.integers(min_value=target.box1_min_cents, max_value=lower_cap)
    )
    box5_cents = data.draw(
        st.integers(min_value=target.box5_min_cents, max_value=target.box5_max_cents)
    )
    boxes = _draw_w2_boxes(target, box1_cents, box5_cents, data)
    saver_amounts = _draw_saver_amounts(True, data)

    swapped_boxes = {"primary": boxes["spouse"], "spouse": boxes["primary"]}
    swapped_saver = {
        "primary": saver_amounts["spouse"],
        "spouse": saver_amounts["primary"],
        "both": saver_amounts["both"],
    }

    assert target.eval_saver(swapped_boxes, swapped_saver) == target.eval_saver(
        boxes, saver_amounts
    )

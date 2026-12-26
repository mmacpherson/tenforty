"""Structural checks for composing the four development evidence groups."""

from dataclasses import replace

import pytest
from hypothesis import given
from hypothesis import strategies as st

from tenforty import FederalItemized
from tests.development_runner import DevelopmentRefusalError, load_development_year
from tests.fixtures.development_preparation import (
    BatchRefusal,
    CombinedFacts,
    WageOwners,
    evaluate_returns_2026,
    result_2026,
)

pytestmark = pytest.mark.requires_graph


@pytest.fixture(scope="module")
def loaded():
    """Authenticate the private graph once for the property sweep."""
    return load_development_year(2026)


def _flags(loaded, group, status):
    flags = dict.fromkeys(loaded.coverage[group]["confirmations"], True)
    if status == "Married/Sep":
        flags["SpouseNotItemizing"] = True
    if group == "active_business" and status != "Married/Joint":
        flags["CoveredWagesEqualCappedBox1"] = True
    return flags


@given(
    status=st.sampled_from(
        ("Single", "Married/Joint", "Married/Sep", "Widow(er)", "Head_of_House")
    ),
    cents=st.integers(6_000_000, 20_000_000),
    election=st.sampled_from(("Auto", "Standard")),
    group=st.sampled_from(("itemized", "business")),
)
def test_zero_group_reduces_to_ordinary(loaded, status, cents, election, group):
    """A valid zero contribution preserves the whole scalar result and records."""
    first = cents // 2 if status == "Married/Joint" else cents
    second = (cents - first) / 100 if status == "Married/Joint" else None
    owners = WageOwners(first / 100, second, second)
    base = CombinedFacts(owners, ordinary=_flags(loaded, "ordinary_income", status))
    flags = _flags(
        loaded, "active_business" if group == "business" else "itemized", status
    )
    args = dict(
        year=2026,
        filing_status=status,
        w2_income=cents / 100,
        standard_or_itemized=election,
        eitc_eligible=False,
    )
    ordinary = result_2026(loaded, base, **args).model_dump()
    if group == "itemized":
        args.update(
            federal_itemized=FederalItemized(regular_tax=0, amt=0),
            state_and_local_taxes=0,
        )
    both = replace(base, **{group: flags})
    assert result_2026(loaded, both, **args).model_dump() == ordinary
    # Also exercise the actual standalone calculation with zero amounts.
    if group == "business" and second is not None:
        args.update(
            filer_self_employment_income=0,
            spouse_self_employment_income=0,
            filer_social_security_wages=first / 100,
            spouse_social_security_wages=second,
        )
    assert (
        result_2026(loaded, replace(both, ordinary=None), **args).model_dump()
        == ordinary
    )


@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_combined_batch(loaded, mode):
    """Preserve mixed policies and original row positions after expansion."""
    owners = WageOwners(80_000)
    ordinary = CombinedFacts(
        owners, ordinary=_flags(loaded, "ordinary_income", "Single")
    )
    business = CombinedFacts(
        owners, business=_flags(loaded, "active_business", "Single")
    )
    item = CombinedFacts(owners, itemized=_flags(loaded, "itemized", "Single"))
    args = dict(
        year=2026,
        filing_status="Single",
        w2_income=[80_000] * 3,
        eitc_eligible=False,
        mode=mode,
    )
    batch = evaluate_returns_2026(loaded, [ordinary, business, item], **args)
    assert batch.height == 3
    assert batch.row(0) == batch.row(1) == batch.row(2)
    bad = replace(ordinary, itemized=item.itemized | {"AcceptDraftScheduleA": False})
    with pytest.raises(BatchRefusal) as exc:
        evaluate_returns_2026(loaded, [ordinary, business, bad], **args)
    assert (exc.value.row_index, exc.value.field) == (
        2,
        "confirmations.AcceptDraftScheduleA",
    )


@pytest.mark.parametrize(
    ("name", "value"),
    [
        ("state_and_local_taxes", 0.01),
        ("federal_itemized", FederalItemized(regular_tax=0, amt=0.01)),
        ("taxable_interest", 0.01),
        ("self_employment_income", 1),
        ("spouse_self_employment_income", 0),
        ("standard_or_itemized", "Itemized"),
    ],
)
def test_non_neutral_group_is_not_discarded(loaded, name, value):
    """Refuse unsupported interactions even if the amount would not change tax."""
    facts = CombinedFacts(
        WageOwners(80_000),
        ordinary=_flags(loaded, "ordinary_income", "Single"),
        business=_flags(loaded, "active_business", "Single"),
        itemized=_flags(loaded, "itemized", "Single"),
    )
    with pytest.raises(DevelopmentRefusalError) as exc:
        result_2026(
            loaded,
            facts,
            year=2026,
            filing_status="Single",
            w2_income=80_000,
            eitc_eligible=False,
            **{name: value},
        )
    assert (exc.value.stage, exc.value.field) == ("prepare", name)


def test_conflicting_or_incomplete_groups(loaded):
    """Ambiguous facts must fail before applying a group's defaults."""
    owners = WageOwners(80_000)
    ordinary = _flags(loaded, "ordinary_income", "Married/Sep")
    itemized = _flags(loaded, "itemized", "Married/Sep")
    business = _flags(loaded, "active_business", "Married/Sep")
    for facts, field in (
        (CombinedFacts(owners), "facts"),
        (
            CombinedFacts(owners, ordinary=ordinary, business={}),
            "confirmations.AcceptDraft8995",
        ),
        (
            CombinedFacts(
                owners, ordinary=ordinary, itemized=itemized | {"SpouseItemizes": True}
            ),
            "facts.itemized",
        ),
        (CombinedFacts(owners, business=business, itemized=itemized), "facts.itemized"),
    ):
        with pytest.raises(DevelopmentRefusalError) as exc:
            result_2026(
                loaded,
                facts,
                year=2026,
                filing_status="Married/Sep",
                w2_income=80_000,
                eitc_eligible=False,
            )
        assert exc.value.field == field

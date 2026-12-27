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


def _both(loaded, owners, status):
    policy = loaded.coverage["ordinary_itemized"]
    flags = _flags(loaded, "ordinary_itemized", status)
    item = {k: flags.pop(k) for k in policy["deduction_confirmations"]}
    return CombinedFacts(owners, ordinary=flags, itemized=item)


@given(
    status=st.sampled_from(
        ("Single", "Married/Joint", "Married/Sep", "Widow(er)", "Head_of_House")
    ),
    data=st.data(),
    election=st.sampled_from(("Auto", "Standard")),
    group=st.sampled_from(("itemized", "business")),
)
def test_zero_group_reduces_to_ordinary(loaded, status, data, election, group):
    """A valid zero contribution preserves the whole scalar result and records."""
    if group == "business":
        low, high = 0, 300_000 if status == "Married/Joint" else 200_000
    else:
        low = 0
        high = 640_200 if status == "Married/Sep" else 5_000_000
        if election == "Auto":
            high = {
                "Married/Sep": 384_350,
                "Married/Joint": 768_700,
                "Widow(er)": 768_700,
            }.get(status, 640_600)
    cents = data.draw(st.integers(low * 100, high * 100))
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
    retirement = dict.fromkeys(loaded.coverage["retirement"]["confirmations"], True)
    assert (
        result_2026(loaded, replace(base, retirement=retirement), **args).model_dump()
        == ordinary
    )
    if group == "itemized":
        args.update(
            federal_itemized=FederalItemized(regular_tax=0, amt=0),
            state_and_local_taxes=0,
        )
    standalone = CombinedFacts(owners, **{group: flags})
    both = (
        _both(loaded, owners, status)
        if group == "itemized"
        else replace(base, business=flags)
    )
    assert result_2026(loaded, both, **args).model_dump() == ordinary
    # Also exercise the actual standalone calculation with zero amounts.
    if group == "business" and second is not None:
        args.update(
            filer_self_employment_income=0,
            spouse_self_employment_income=0,
            filer_social_security_wages=first / 100,
            spouse_social_security_wages=second,
        )
    assert result_2026(loaded, standalone, **args).model_dump() == ordinary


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
    both = _both(loaded, owners, "Single")
    bad = replace(both, itemized=both.itemized | {"AcceptDraftScheduleA": False})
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
    both = _both(loaded, owners, "Married/Sep")
    for facts, field in (
        (CombinedFacts(owners), "facts"),
        (
            CombinedFacts(owners, ordinary=ordinary, business={}),
            "confirmations.AcceptDraft8995",
        ),
        (
            replace(both, ordinary=both.ordinary | {"SpouseItemizes": True}),
            "confirmations.SpouseNotItemizing",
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


def test_zero_itemized_amounts_reach_schedule_a(loaded):
    """Retain the Auto selector in the graph and explicit zero components in the echo."""
    from tests.fixtures.development_preparation import SCALAR, _prepare

    owners = WageOwners(80_000)
    facts = _both(loaded, owners, "Single")
    kwargs = dict(
        year=2026,
        filing_status="Single",
        w2_income=80_000,
        eitc_eligible=False,
        standard_or_itemized="Auto",
        federal_itemized=FederalItemized(regular_tax=0, amt=0),
    )
    bound = SCALAR.bind(**kwargs)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    assert (
        prepared.node_inputs[loaded.coverage["input_nodes"]["us_schedule_a_Use"]] == 2
    )
    frame = evaluate_returns_2026(loaded, facts, **kwargs)
    for name in ("regular_tax", "amt"):
        assert frame["federal_itemized_" + name].to_list() == [0]


@pytest.mark.parametrize("spouse_itemizes", [False, True])
def test_separate_forced_deduction_needs_age_credit_answer(loaded, spouse_itemizes):
    """A smaller forced deduction can leave tax even without an ISO adjustment."""
    facts = _both(loaded, WageOwners(10_000), "Married/Sep")
    flags = dict(facts.ordinary)
    if spouse_itemizes:
        del flags["SpouseNotItemizing"]
        flags["SpouseItemizes"] = True
    with pytest.raises(DevelopmentRefusalError) as exc:
        result_2026(
            loaded,
            replace(facts, ordinary=flags),
            year=2026,
            filing_status="Married/Sep",
            w2_income=10_000,
            eitc_eligible=False,
            filer_65_or_older=True,
            standard_or_itemized="Auto" if spouse_itemizes else "Itemized",
        )
    assert (exc.value.stage, exc.value.field) == ("prepare", "lived_with_spouse")


@pytest.mark.parametrize(
    "key", ["NoLine12fCharity", "BeforeSection68", "NoSALTExclusions"]
)
def test_combined_deduction_facts_have_one_owner(loaded, key):
    """Reject an unconfirmed deduction condition or a duplicate answer."""
    facts = _both(loaded, WageOwners(80_000), "Single")
    for bad, field in (
        (
            replace(facts, itemized=facts.itemized | {key: False}),
            "confirmations." + key,
        ),
        (replace(facts, ordinary=facts.ordinary | {key: True}), "facts.itemized"),
    ):
        with pytest.raises(DevelopmentRefusalError) as exc:
            result_2026(
                loaded,
                bad,
                year=2026,
                filing_status="Single",
                w2_income=80_000,
                eitc_eligible=False,
            )
        assert exc.value.field == field

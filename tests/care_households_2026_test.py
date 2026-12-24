"""Check the explicit care variant in the development graph."""

from dataclasses import replace
from decimal import Decimal

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    DevelopmentReturnRequest,
    admit_and_prepare,
    evaluate_development_return,
    load_development_year,
)


def _request(loaded, status, wages, children, people, expenses, limit):
    (household,) = [
        h for h in loaded.coverage["households"] if h["filing_status"] == status
    ]
    policy = household["care"]
    amounts = {owner: {"w2_box10": 0} for owner in wages}
    amounts["return"] = {
        "qualifying_children": children,
        "other_dependents": 0,
        "supplied_limit": limit,
        "qualifying_persons": people,
        "qualified_expenses": expenses,
    }
    return DevelopmentReturnRequest(
        filing_status=status,
        route="Ordinary",
        confirmations=dict.fromkeys(policy["confirm_true"], True),
        spouse_confirmations=dict.fromkeys(household["spouse_confirm_true"], True),
        exclusions=dict.fromkeys(policy["exclude_true"], True),
        w2_boxes={owner: {1: value, 5: value} for owner, value in wages.items()},
        variant="care",
        variant_amounts=amounts,
    )


@pytest.mark.requires_graph
def test_care_policy_and_refusals():
    """Require explicit provider facts, qualifying counts, expenses and both benefit amounts."""
    loaded = load_development_year(2026)
    for household in loaded.coverage["households"]:
        status = household["filing_status"]
        wages = (
            {"primary": 75000}
            if status != "Married/Joint"
            else {"primary": 72500, "spouse": 2500}
        )
        care = household["care"]
        dependents = household["dependents"]
        assert set(care["confirm_true"]) == (
            set(dependents["confirm_true"]) - {"NoOtherCreditsClaimed"}
        ) | {
            "CareAndDependentCreditsOnly",
            "QualifyingChildrenUnder13DuringCare",
            "AllCarePersonsIncluded",
            "EligibleUnrelatedLicensedCenter",
            "ProviderNameAddressEINAndPaymentVerified",
            "WorkRelatedCarePaidAndIncurredThisYear",
            "NoReimbursementsOrCarryovers",
            "NoPartIIIBenefits",
            "ActualWagesOnlyNoDeemedIncome",
            "NoCommunityAllocation",
        }
        for key in (
            "count_total",
            "box1",
            "exclude_true",
            "whole_cents",
            "amounts_nonnegative",
            "amounts_whole_cents",
        ):
            assert care[key] == dependents[key]
        req = _request(loaded, status, wages, 2, 2, 6000, 0)
        admit_and_prepare(loaded, req)
        with pytest.raises(DevelopmentRefusalError) as exc:
            evaluate_development_return(loaded, req)
        assert (exc.value.stage, exc.value.field) == (
            "evaluate",
            "us_form_8812_Mismatch",
        )
        for fact in req.confirmations:
            flags = dict(req.confirmations)
            for value in (False, None):
                if value is None:
                    del flags[fact]
                else:
                    flags[fact] = value
                with pytest.raises(DevelopmentRefusalError) as exc:
                    admit_and_prepare(loaded, replace(req, confirmations=flags))
                assert exc.value.field == "confirmations." + fact
        for owner, fields in req.variant_amounts.items():
            for name in fields:
                partial = dict(fields)
                del partial[name]
                with pytest.raises(DevelopmentRefusalError) as exc:
                    admit_and_prepare(
                        loaded,
                        replace(
                            req, variant_amounts={**req.variant_amounts, owner: partial}
                        ),
                    )
                assert exc.value.field == f"variant_amounts.{owner}.{name}"
        for owner, field, bad in [
            *((owner, "w2_box10", 1) for owner in wages),
            ("primary", "w2_box10", Decimal("1e-400")),
            ("return", "other_dependents", 1),
            ("return", "qualifying_persons", 0),
            ("return", "qualifying_persons", 3),
            ("return", "qualifying_persons", Decimal("1.00000000000000000000001")),
            ("return", "qualified_expenses", 0),
            ("return", "qualified_expenses", Decimal("10.000000000000000000001")),
        ]:
            changed = {
                **req.variant_amounts,
                owner: {**req.variant_amounts[owner], field: bad},
            }
            with pytest.raises(DevelopmentRefusalError) as exc:
                admit_and_prepare(loaded, replace(req, variant_amounts=changed))
            assert exc.value.stage == "admit"

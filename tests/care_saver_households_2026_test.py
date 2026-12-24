"""Joint development returns with care, saver and child credits."""

from copy import deepcopy
from dataclasses import replace
from decimal import Decimal, localcontext

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    DevelopmentReturnRequest,
    admit_and_prepare,
    load_development_year,
)

pytestmark = pytest.mark.requires_graph


def _joint(coverage):
    (joint,) = [
        h for h in coverage["households"] if h["filing_status"] == "Married/Joint"
    ]
    return joint


def _request(loaded, boxes, amounts):
    policy = _joint(loaded.coverage)["care_saver"]
    return DevelopmentReturnRequest(
        filing_status="Married/Joint",
        route="Ordinary",
        confirmations=dict.fromkeys(policy["confirm_true"], True),
        spouse_confirmations=dict.fromkeys(policy["spouse_confirm_true"], True),
        exclusions=dict.fromkeys(policy["exclude_true"], True),
        w2_boxes=boxes,
        variant="care_saver",
        variant_amounts=amounts,
    )


def _probe(loaded):
    # Admission only. The synthetic limit is for checking decimal preservation.
    return _request(
        loaded,
        {o: {1: 40000, 5: 40000} for o in ("primary", "spouse")},
        {
            **{
                o: {
                    "w2_box10": 0,
                    "roth_ira": 0,
                    "w2_box12_code_d": 0,
                    "prior_distributions_owner_only": 0,
                }
                for o in ("primary", "spouse")
            },
            "both": {"prior_distributions_joint_years": 0},
            "return": {
                "qualifying_children": 1,
                "other_dependents": 0,
                "qualifying_persons": 1,
                "qualified_expenses": 2500,
                "supplied_limit": Decimal("1.2345"),
            },
        },
    )


def test_care_saver_policy():
    """Require both owners and replace mutually exclusive credit confirmations."""
    loaded = load_development_year(2026)
    households = loaded.coverage["households"]
    assert [h["filing_status"] for h in households if "care_saver" in h] == [
        "Married/Joint"
    ]
    joint = _joint(loaded.coverage)
    policy = joint["care_saver"]
    care = joint["care"]
    saver = joint["saver_credit"]
    assert set(policy["confirm_true"]) == (
        (set(care["confirm_true"]) | set(saver["confirm_true"]))
        - {"CareAndDependentCreditsOnly", "NoOtherCredits", "NoDependents"}
    ) | {"CareSaverAndDependentCreditsOnly"}
    assert policy["spouse_confirm_true"] == saver["spouse_confirm_true"]
    for key in (
        "box1",
        "whole_cents",
        "exclude_true",
        "count_total",
        "inactive_care_zero",
        "inactive_dependents_zero",
    ):
        assert policy[key] == care[key]
    assert policy["inactive_saver_zero"] == []
    expected = deepcopy(care["required_amounts"])
    expected["us_form_8812_L13"]["whole_cents"] = False
    expected.update(
        {k: {**v, "whole_cents": True} for k, v in saver["required_amounts"].items()}
    )
    assert policy["required_amounts"] == expected
    req = _probe(loaded)
    for bucket in ("confirmations", "spouse_confirmations"):
        for key in getattr(req, bucket):
            flags = dict(getattr(req, bucket))
            for bad in (False, None):
                if bad is None:
                    del flags[key]
                else:
                    flags[key] = bad
                with pytest.raises(DevelopmentRefusalError) as exc:
                    admit_and_prepare(loaded, replace(req, **{bucket: flags}))
                assert exc.value.field == f"{bucket}.{key}"
    for owner, fields in req.variant_amounts.items():
        for name in fields:
            partial = deepcopy(req.variant_amounts)
            del partial[owner][name]
            with pytest.raises(DevelopmentRefusalError) as exc:
                admit_and_prepare(loaded, replace(req, variant_amounts=partial))
            assert exc.value.field == f"variant_amounts.{owner}.{name}"


def test_per_amount_cent_policy():
    """Exercise both override directions and inheritance independently of tax values."""
    loaded = load_development_year(2026)
    req = _probe(loaded)
    nodes = loaded.coverage["input_nodes"]
    values = admit_and_prepare(loaded, req).node_inputs
    assert values[nodes["us_form_8812_L13"]] == 1.2345
    assert values[nodes["us_form_8880_L1a"]] == 0
    modified = replace(loaded, coverage=deepcopy(loaded.coverage))
    policy = _joint(modified.coverage)["care_saver"]
    rules = policy["required_amounts"]
    assert policy["amounts_whole_cents"] is True
    del rules["us_form_8812_L13"]["whole_cents"]
    with pytest.raises(DevelopmentRefusalError) as exc:
        admit_and_prepare(modified, req)
    assert exc.value.field == "variant_amounts.return.supplied_limit"
    policy["amounts_whole_cents"] = False
    admit_and_prepare(modified, req)
    bad = deepcopy(req.variant_amounts)
    bad["primary"]["roth_ira"] = Decimal("10.01000000000000000000000000000001")
    with localcontext(prec=3), pytest.raises(DevelopmentRefusalError) as exc:
        admit_and_prepare(modified, replace(req, variant_amounts=bad))
    assert exc.value.field == "variant_amounts.primary.roth_ira"
    for invalid in (0, 1, None, "false"):
        rules["us_form_8880_L1a"]["whole_cents"] = invalid
        with pytest.raises(DevelopmentRefusalError) as exc:
            admit_and_prepare(modified, req)
        assert (exc.value.stage, exc.value.field) == (
            "admit",
            "care_saver.required_amounts",
        )

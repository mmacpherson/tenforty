"""Keep the development manifest's provisional decisions discoverable."""

import json
from pathlib import Path

import pytest

MANIFEST = (
    Path(__file__).resolve().parents[1]
    / "tenforty-spec/development/us_tax_graph_2026.manifest.json"
)


def _check_catalog(coverage):
    assert coverage["active_business"]["provisional_item"] == "BusinessDeduction"
    bindings = {"/coverage/active_business/provisional_item": "BusinessDeduction"}
    for key, item in (("limit", "ChildCreditLimit"), ("earned", "EarnedIncome8812")):
        assert coverage["investment_eic"][key] == item
        bindings[f"/coverage/investment_eic/{key}"] = item
    assert coverage["credit_chain"]["earned"] == "CreditEarnings"
    bindings["/coverage/credit_chain/earned"] = "CreditEarnings"
    extension = coverage["business_extension"]
    assert extension["provisional_item"] == "BusinessDeduction"
    assert extension["phase_in"] == "BusinessPhaseIn"
    bindings["/coverage/business_extension/provisional_item"] = "BusinessDeduction"
    bindings["/coverage/business_extension/phase_in"] = "BusinessPhaseIn"
    assert coverage["itemized"]["provisional_item"] == "ItemizedWorksheet"
    bindings["/coverage/itemized/provisional_item"] = "ItemizedWorksheet"
    assert coverage["ordinary_itemized"]["provisional_item"] == "ItemizedWorksheet"
    bindings["/coverage/ordinary_itemized/provisional_item"] = "ItemizedWorksheet"
    assert coverage["preferential_itemized"]["provisional_item"] == "ItemizedWorksheet"
    bindings["/coverage/preferential_itemized/provisional_item"] = "ItemizedWorksheet"
    for key, item in {
        "regular": "OrdinaryRoute",
        "special": "ScheduleDWorksheet",
        "amt": "PreferentialAMT",
        "niit": "GainNIIT",
    }.items():
        for group in ("preferential_income", "preferential_itemized"):
            assert coverage[group][key] == item
            bindings[f"/coverage/{group}/{key}"] = item
    for item, key, groups in (
        ("DistributionLines", "placement", ("retirement",)),
        ("DependentDeduction", "worksheet", ("claimable",)),
        ("SocialSecurityWorksheet", "benefits", ("retirement",)),
        ("InvestmentNIIT", "niit", ("retirement",)),
        (
            "BaseAMT",
            "base_amt",
            (
                "ordinary_income",
                "ordinary_itemized",
                "active_business",
                "business_extension",
                "itemized",
            ),
        ),
        (
            "InvestmentNIIT",
            "investment_niit",
            ("ordinary_income", "ordinary_itemized", "business_extension"),
        ),
        ("EICLookup", "eic_worksheet", ("investment_eic", "family_credits")),
    ):
        for group in groups:
            assert coverage[group][key] == item
            bindings[f"/coverage/{group}/{key}"] = item
    expected = {
        "refunds_L18a": ("EarnedIncome8812", "provisional_earned_income"),
        "us_form_8812_L13": ("ChildCreditLimit", "supplied_limit"),
        "se_scope_Supplied": ("BusinessDeduction", "provisional_line_13b"),
    }
    for i, household in enumerate(coverage["households"]):
        root = f"/coverage/households/{i}"
        assert household["required_route"] == "Ordinary"
        bindings[f"{root}/required_route"] = "OrdinaryRoute"
        for variant, policy in household.items():
            if not isinstance(policy, dict):
                continue
            for key, descriptor in policy.get("required_amounts", {}).items():
                item = descriptor.get("provisional_item")
                field = descriptor["field"]
                if key in expected:
                    assert (item, field) == expected[key]
                if field.startswith(("provisional_", "supplied_")):
                    assert item
                if item is not None:
                    assert key in coverage["input_nodes"]
                    bindings[f"{root}/{variant}/required_amounts/{key}"] = item

    declared = {}
    sources = {
        "EarnedIncome8812": "i1040s8.pdf",
        "CreditEarnings": "p503.pdf",
        "OrdinaryRoute": "i1040gi.pdf",
        "ChildCreditLimit": "i1040s8.pdf",
        "BusinessDeduction": "i8995.pdf",
        "BusinessPhaseIn": "i8995a.pdf",
        "ItemizedWorksheet": "i1040sca.pdf",
        "ScheduleDWorksheet": "i1040sd.pdf",
        "PreferentialAMT": "i6251.pdf",
        "DistributionLines": "i1040gi.pdf",
        "DependentDeduction": "i1040gi.pdf",
        "SocialSecurityWorksheet": "i1040gi.pdf",
        "BaseAMT": "i6251.pdf",
        "InvestmentNIIT": "i8960.pdf",
        "EICLookup": "i1040gi.pdf",
        "GainNIIT": "i8960.pdf",
    }
    items = coverage["provisional_items"]
    assert sorted(item["id"] for item in items) == sorted(sources)
    for item in items:
        assert (
            item["source"] == "https://www.irs.gov/pub/irs-pdf/" + sources[item["id"]]
        )
        assert item["replace_when"].strip() and item["paths"]
        if item["id"] == "OrdinaryRoute":
            assert "line 16 method selection" in item["replace_when"]
            assert (
                "Qualified Dividends and Capital Gain Tax Worksheet"
                in item["replace_when"]
            )
            assert "Tax Table" not in item["replace_when"]
        if item["id"] in ("BusinessDeduction", "BusinessPhaseIn"):
            for reference in ("surviving-spouse", "$201,750", "$403,500"):
                assert reference in item["replace_when"]
        if item["id"] == "BusinessPhaseIn":
            for reference in ("UBIA", "199A(i)", "199A(d)(3)", "reduced QBI"):
                assert reference in item["replace_when"]
        if item["id"] == "PreferentialAMT":
            for reference in ("line 13", "15%", "55(b)(3)(C)(ii)", "1(h)(1)(C)(ii)"):
                assert reference in item["replace_when"]
        for path in item["paths"]:
            assert path not in declared
            declared[path] = item["id"]
    assert declared == bindings


def test_provisional_catalog():
    """Check both directions, including a new provisional binding without a catalog entry."""
    coverage = json.loads(MANIFEST.read_bytes())["coverage"]
    _check_catalog(coverage)
    coverage["households"][0]["new_variant"] = {
        "required_amounts": {
            "se_scope_Supplied": {
                "field": "provisional_line_13b",
                "provisional_item": "BusinessDeduction",
            }
        }
    }
    with pytest.raises(AssertionError):
        _check_catalog(coverage)

"""Release boundaries for the spec compiler, sync and distribution builds."""

import hashlib
import json
import tarfile
import zipfile

import pytest

from scripts.check_form_archives import FEDERAL_FILES, check_archive
from scripts.forms_sync import ROOT, SPEC, released_files, sync

INDEX = SPEC / "generated/released.json"
PACKAGE = ROOT / "src/tenforty/forms"
DEVELOPMENT = SPEC / "development"


def test_release_inventory_and_development_pair():
    """Keep the committed development graph distinct and bound to its manifest."""
    shipped = released_files(INDEX)
    assert shipped.keys() == {p.name for p in PACKAGE.glob("*.json")}
    manifests = list(DEVELOPMENT.glob("us_tax_graph_*.manifest.json"))
    assert manifests
    expected = set()
    for path in manifests:
        manifest = json.loads(path.read_bytes())
        year = manifest["year"]
        graph = DEVELOPMENT / f"us_tax_graph_{year}.json"
        expected.update((graph, path))
        assert year not in shipped.values()
        assert path == graph.with_suffix(".manifest.json")
        assert manifest["stage"] == "development"
        assert (
            manifest["graph_sha256"] == hashlib.sha256(graph.read_bytes()).hexdigest()
        )
        data = json.loads(graph.read_bytes())
        assert data["meta"]["year"] == year
        assert data["nodes"] and data["outputs"] and not data["imports"]
        assert manifest["inventory"]
    assert set(DEVELOPMENT.glob("*.json")) == expected


def test_development_2026_wage_contract():
    """Pin both admission policies independently of their Haskell representation.

    Boundary derivations and IRS sources are in fixtures/wages-2026/admission.md
    and fixtures/joint-wages-2026/evidence.md. The Haskell tests separately vary
    each fact and adjacent cents through the real admission functions.
    """
    path = DEVELOPMENT / "us_tax_graph_2026.json"
    coverage = json.loads(path.with_suffix(".manifest.json").read_bytes())["coverage"]
    graph = json.loads(path.read_bytes())
    assert coverage["kind"] == "wage_households"
    (output,) = graph["outputs"]
    assert coverage["output"] == {
        "form": "us_1040",
        "line": "L24a",
        "node": "us_1040_L24a_total_tax",
    }
    assert graph["nodes"][str(output)]["name"] == coverage["output"]["node"]
    assert coverage["require_zero"] == [
        "us_form_6251_A11",
        "us_form_8959_L12_additional_medicare_wages_rrta",
        "us_form_8889_Invalid",
        "us_form_8889_Excess",
        "us_schedule_1_LowAGI_eic",
        "us_form_8812_Mismatch",
        "us_form_2441_Benefits",
        "se_scope_LowSE_earnings",
        "se_scope_Ceiling",
        "us_form_6251_OverBand",
        "se_scope_Minimum",
        "se_scope_Mismatch",
        "wages_OverNIIT",
        "us_form_8995_Over",
        "us_schedule_a_Over",
        "us_form_6251_SeparateAdjustment",
    ]
    assert set(coverage["require_zero"]) <= {
        node.get("name") for node in graph["nodes"].values()
    }
    inputs = coverage["input_nodes"]
    indiana = {key for key in inputs if key.startswith("in_it40_")}
    assert indiana == {
        "in_it40_" + k
        for k in "After2011 AllocatedA EqualBusiness Place UnitsA Children CountyA CountyB Dependents FirstYear Ohio UiA Property Rent Transfer Treasury WageA".split()
    }
    assert indiana <= set(coverage["excluded_inputs_zero"])
    va = {name for name in inputs if name.startswith("va_760_")}
    assert va == {
        "va_760_" + key
        for key in [
            "Treasury",
            "OtherMuni",
            "FlatA",
            "FlatB",
            "PartnerWages",
            "PartnerInterest",
            "PartnerPension",
            "PartnerUI",
            "ForgoAge",
            "SeparateAfagi",
            "PartnerInvestments",
            "PartnerOther",
            "PartnerBenefits",
            "PartnerAddition",
            "PartnerTreasury",
            "SeparateVagi",
            "AdditionalClaims",
            "DependentVagi",
            "CreditOption",
            "StatePaid",
            "Property",
            "Mortgage",
        ]
    }
    assert va <= set(coverage["excluded_inputs_zero"])
    nj = {name for name in inputs if name.startswith("nj_1040_")}
    assert nj == {
        "nj_1040_" + key
        for key in (
            "WageAdd",
            "IraA",
            "IraB",
            "ValueA",
            "ValueB",
            "BasisA",
            "BasisB",
            "Contributed",
            "Recovered",
            "Employer",
            "Expected",
            "Age62",
            "Partner62",
            "PartnerPension",
            "EligibleOther",
            "SpecialEligible",
            "OtherUnearned",
            "Students",
            "OtherDependents",
            "UnderSix",
            "Treasury",
            "OtherMuni",
            "Medical",
            "Property",
            "Rent",
            "AgeOnly",
        )
    }
    assert nj <= set(coverage["excluded_inputs_zero"])
    az = {name for name in inputs if name.startswith("az_140_")}
    assert az == {
        "az_140_" + key
        for key in "OtherMuni Treasury LaterNet GainCap KeepSalt PublicA PublicB Military Parents Young Older Itemize Gifts Medical AllowedMedical Care CareCredit Withheld Estimated Extension".split()
    }
    assert az <= set(coverage["excluded_inputs_zero"])
    ga = {name for name in inputs if name.startswith("ga_500_")}
    assert ga == {
        "ga_500_" + key
        for key in "AgeA AgeB DisabledA DisabledB WagesA WagesB IncomeA IncomeB OtherMuni Treasury Dependents Children UnderSix LowClaim JointLimit Itemizer Withheld Estimated".split()
    }
    assert ga <= set(coverage["excluded_inputs_zero"])
    ia = {name for name in inputs if name.startswith("ia_1040_")}
    assert ia == {
        "ia_1040_" + key
        for key in "Senior Boxes Dependents Treasury Municipal Retirement PartnerIncome PartnerTaxable School Books CapDeduction ColumnB".split()
    }
    assert ia <= set(coverage["excluded_inputs_zero"])
    assert (
        len(inputs)
        == len(graph["inputs"])
        == 90 + len(nj) + len(indiana) + len(va) + len(az) + len(ia) + len(ga)
    )
    assert set(inputs.values()) == {
        graph["nodes"][str(i)]["name"] for i in graph["inputs"]
    }
    assert coverage["box_descriptors"] == {
        "us_schedule_se_b_L8a": {"owner": "business_owner", "box": 3},
        "us_schedule_se_L8a": {"owner": "business_owner", "box": 3},
        "wages_First": {"owner": "primary", "box": 1},
        "wages_Second": {"owner": "spouse", "box": 1},
        "wages_FirstMed": {"owner": "primary", "box": 5},
        "wages_SecondMed": {"owner": "spouse", "box": 5},
    }
    primary = ["wages_First", "wages_FirstMed"]
    both = [*primary, "wages_Second", "wages_SecondMed"]
    ordinary = coverage["ordinary_income"]
    gains = coverage["preferential_income"]
    assert (
        {"refunds_Barred", "us_form_8812_AutoLimit"}
        <= set(coverage["investment_eic"]["inputs"])
        <= set(gains["zero_inputs"])
    )
    assert set(ordinary["zero_inputs"]) - set(gains["zero_inputs"]) == {
        "wages_L3a",
        "us_schedule_d_L7",
        "us_schedule_d_L15",
        "us_schedule_d_L18",
        "us_schedule_d_L19",
    }
    assert set(gains["zero_inputs"]) < set(ordinary["zero_inputs"])
    assert set(ordinary["allow_nonzero"]) == {
        "us_form_6251_A11",
        "wages_OverNIIT",
        coverage["eic_floor_guard"],
        coverage["wage_medicare_guard"],
        "us_form_6251_OverBand",
    }
    assert inputs.keys() - set(ordinary["zero_inputs"]) == {
        "us_schedule_r_Apart",
        "us_schedule_1_NetOther",
        "us_form_6251_A2i",
        *both,
        "us_schedule_b_L1",
        "us_schedule_b_L5",
        "us_schedule_1_L5",
        "us_schedule_1_L8z",
        "wages_L2a",
        "wages_FilerBlind",
        "wages_SpouseBlind",
        "us_schedule_1a_L4a",
        "us_schedule_1a_L16a",
        "us_schedule_1a_L28a",
        "us_schedule_1a_Filer65",
        "us_schedule_1a_Spouse65",
    }
    assert set(coverage["excluded_inputs_zero"]) == inputs.keys() - set(both) - set(
        coverage["households"][0]["inactive_saver_zero"]
        + coverage["households"][0]["inactive_hsa_zero"]
        + coverage["households"][0]["inactive_social_security_zero"]
        + coverage["households"][0]["inactive_investment_zero"]
        + coverage["households"][0]["inactive_se_zero"]
        + coverage["households"][0]["inactive_refund_zero"]
        + coverage["households"][0]["inactive_care_zero"]
        + coverage["households"][0]["inactive_dependents_zero"]
    )
    single, joint, head, separate, survivor = coverage["households"]
    assert survivor["filing_status"] == "Widow(er)"
    assert survivor["required_variant"] == ["dependents", "eic_children", "eic_three"]
    assert separate["filing_status"] == "Married/Sep"
    assert head["filing_status"] == "Head_of_House"
    assert head["required_variant"] == [
        "dependents",
        "care",
        "eic_children",
        "eic_three",
    ]
    for policy, status, boxes, low, high in [
        (single, "Single", primary, 19_540, 200_000),
        (joint, "Married/Joint", both, 26_820, 250_000),
    ]:
        assert policy["filing_status"] == status
        assert policy["required_route"] == "Ordinary"
        assert (
            policy["confirm_true"]
            == (
                "Under65 NotBlind NotClaimable ResidentAllYear NoDependents OneW2 WagesOnly "
                "StandardDeduction NoAdjustments NoAdditionalDeductions NoCredits "
                "NoOtherTaxes NoForm1062"
            ).split()
        )
        assert (
            policy["exclude_true"]
            == (
                "NoQualifyingChildForEIC NoOtherAMTItems NoForm2555 NoForm4972 "
                "NoForm8978 NoScheduleJ NoSchedule2Line1z NoForeignTaxCredit "
                "NoForm4137Tips NoForm8919Wages NoRailroadCompensation"
            ).split()
        )
        assert policy["spouse_confirm_true"] == (
            ["Under65", "NotBlind", "NotClaimable", "ResidentAllYear", "OneW2"]
            if policy is joint
            else []
        )
        assert sorted(policy["required_boxes"]) == sorted(boxes)
        assert set(policy["inactive_boxes_zero"]) == set(both) - set(boxes)
        assert policy["whole_cents"] is (policy is joint)
        assert policy["box1"]["positive_per_owner"] is True
        assert policy["box5"]["nonnegative_per_owner"] is True
        for field, minimum in [("box1", low), ("box5", 0)]:
            assert policy[field]["total_min_inclusive"] == minimum
            assert policy[field]["total_max_inclusive"] == high
        assert "rp-25-32.pdf" in policy["box1"]["min_source"]
        assert "f6251.pdf" in policy["box1"]["max_source"]
        assert "f8959.pdf" in policy["box5"]["source"]


@pytest.mark.parametrize(
    "fault",
    ["extra", "missing", "wrong year", "bad digest", "development", "stale target"],
)
def test_sync_rejects_before_touching_package(tmp_path, fault):
    """Each invalid source or destination must leave every packaged byte intact."""
    dist = tmp_path / "dist"
    target = tmp_path / "forms"
    dist.mkdir()
    target.mkdir()
    index = tmp_path / "index.json"
    index.write_bytes(b'[[2000, ["us_example_2000.json"]]]')
    name = "us_example_2000.json"
    (target / name).write_bytes(b"original")
    graph = {"meta": {"year": 2000, "form_id": "us_example"}, "nodes": {"0": {}}}
    (dist / name).write_bytes(json.dumps(graph).encode())
    graph["meta"]["form_id"] = "resolved"
    resolved = json.dumps(graph).encode()
    (dist / "us_tax_graph_2000.json").write_bytes(resolved)
    manifest = {"year": 2000, "graph_sha256": hashlib.sha256(resolved).hexdigest()}
    if fault == "extra":
        (dist / "us_tax_graph_2099.json").touch()
    elif fault == "missing":
        (dist / name).unlink()
    elif fault == "wrong year":
        manifest["year"] = 2099
    elif fault == "bad digest":
        manifest["graph_sha256"] = "0" * 64
    elif fault == "development":
        manifest["stage"] = "development"
    else:
        (target / "extra.json").touch()
    (dist / "us_tax_graph_2000.manifest.json").write_bytes(
        json.dumps(manifest).encode()
    )
    before = {p: p.read_bytes() for p in target.iterdir()}
    with pytest.raises(ValueError):
        sync(dist, target, index)
    assert {p: p.read_bytes() for p in target.iterdir()} == before


@pytest.mark.parametrize("suffix", [".whl", ".tar.gz"])
def test_archive_check_rejects_a_development_graph(tmp_path, suffix):
    """Check a complete archive before and after injecting an unlisted graph."""
    artifact = tmp_path / ("example" + suffix)
    prefix = "tenforty/forms/" if suffix == ".whl" else "example/src/tenforty/forms/"
    names = [prefix + name for name in released_files(INDEX)]

    names.extend(
        prefix.removesuffix("forms/") + "federal/" + name for name in FEDERAL_FILES
    )

    def build():
        if suffix == ".whl":
            with zipfile.ZipFile(artifact, "w") as wheel:
                for name in names:
                    wheel.writestr(name, b"")
        else:
            with tarfile.open(artifact, "w:gz") as sdist:
                for name in names:
                    sdist.addfile(tarfile.TarInfo(name))

    build()
    check_archive(artifact)
    names.append(prefix + "us_tax_graph_2099.json")
    build()
    with pytest.raises(ValueError, match="2099"):
        check_archive(artifact)

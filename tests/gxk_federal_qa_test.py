"""Private Python-to-Rust federal natural-input replay."""

import struct

import pytest

from tenforty.errors import GraphInputError, GraphResourceError
from tenforty.models import TaxReturnInput, UnsupportedReturnError

from .fixtures.helpers import native_graph_module

pytestmark = pytest.mark.requires_graph


@pytest.fixture
def native_qa():
    """Return the extension carrying the private natural-solve transport."""
    return native_graph_module()


@pytest.fixture
def qa(monkeypatch, native_qa):
    """Inject the separately built feature extension into the private adapter."""
    from tenforty import _exact_federal_qa

    monkeypatch.setattr(
        _exact_federal_qa, "_native", lambda: native_qa._qa_natural_federal
    )
    return _exact_federal_qa.run


def test_python_raw_se_activation_and_replay_budget(qa):
    """Use a shipped raw carrier to witness activation without tax snapshots."""
    se_wages = ("us_schedule_se_L5_w2_ss_wages",)
    options = dict(year=2024, w2_income=10.0, qa_outputs=se_wages)
    assert qa(10.0, **options)["point"] == {"n": "0", "d": "1"}
    assert qa(10.0, self_employment_income=2.0, **options)["point"] == {
        "n": "10",
        "d": "1",
    }
    bounds = (0.0, 4.0)
    result = qa(10.0, qa_bounds=bounds, for_input="self_employment_income", **options)
    assert result["result"]["bits"] == struct.pack(">d", 4.0).hex()
    assert result["replays"] == 1
    assert result["supplied"] == ["w2_income", "year"]
    with pytest.raises(GraphResourceError) as error:
        qa(
            10.0,
            qa_bounds=bounds,
            qa_work=result["work_before_replay"],
            for_input="self_employment_income",
            **options,
        )
    assert error.value.stage == "replay"


def test_python_keeps_pre_lift_ordinary_and_model_acknowledgment(qa):
    """The qualified-axis overlay must start from the original ordinary amount."""
    outputs = ("us_1040_L3b_ordinary_dividends", "us_form_8960_L2_ordinary_dividends")
    options = dict(
        year=2025,
        for_input="qualified_dividends",
        qa_bounds=(-0.0, 4.0),
        qa_outputs=outputs,
    )
    answer = qa(4.0, qualified_dividends=10.0, ordinary_dividends=2.0, **options)
    assert answer["result"]["bits"] == "8000000000000000"
    assert answer["provenance"] == "raw_arguments"
    model = TaxReturnInput(qualified_dividends=10.0, ordinary_dividends=2.0)
    assert model.ordinary_dividends == 10.0
    with pytest.raises(ValueError, match="provenance"):
        qa(4.0, qa_model=model, **options)
    accepted = qa(20.0, qa_model=model, qa_acknowledge_normalized=True, **options)
    assert accepted["provenance"] == "normalized_model"
    assert model.ordinary_dividends == 10.0


def test_python_qa_validation_and_graph_input_refusals(qa):
    """Preserve input model domains and fail closed outside graph scope.

    Every in-scope state is admitted since PR3 (tests/gxk_state_natural_test.py);
    a state outside graph scope still refuses before any native work.
    """
    with pytest.raises(ValueError):
        qa(0.0, qualified_dividends=4.0, ordinary_dividends=float("-inf"))
    with pytest.raises(UnsupportedReturnError, match="not yet validated"):
        qa(0.0, state="MD")
    with pytest.raises(GraphInputError) as error:
        qa(0.0, qa_outputs=("us_schedule_eic_EITC",))
    assert error.value.code == "required_fact"
    assert error.value.identifier == "eitc_eligible"


def test_private_graph_identity_fails_closed(qa, monkeypatch, tmp_path):
    """Reject modified package bytes before native preparation."""
    from tenforty import _exact_federal_qa

    original_dir = _exact_federal_qa._forms_dir()
    graph = "us_tax_graph_2025.json"
    manifest = "us_tax_graph_2025.manifest.json"
    (tmp_path / graph).write_bytes((original_dir / graph).read_bytes() + b"\n")
    (tmp_path / manifest).write_bytes((original_dir / manifest).read_bytes())
    monkeypatch.setattr(_exact_federal_qa, "_forms_dir", lambda: tmp_path)
    with pytest.raises(ValueError, match="identity check failed"):
        qa(0.0)


def test_private_transport_bounds_and_exact_inclusive_policy(qa):
    """Bound private inputs and carry the Rust configuration error."""
    outputs = ("us_1040_L1a_wages",)
    with pytest.raises(ValueError, match="transport limit"):
        qa(0.0, ordinary_dividends="0" * 129, qa_outputs=outputs)
    with pytest.raises(GraphResourceError) as limited:
        qa(0.0, qa_outputs=outputs, qa_work=0)
    assert limited.value.stage == "prepare"
    assert limited.value.node is None
    with pytest.raises(GraphInputError) as invalid:
        qa(0.0, qa_outputs=outputs, qa_bounds=(0.0, 4.0), qa_tolerance=-1.0)
    assert invalid.value.code == "invalid_config"
    accepted = qa(1.0, qa_outputs=outputs, qa_bounds=(0.0, 4.0), qa_tolerance=1.0)
    assert accepted["result"]["bits"] == "0000000000000000"


def test_qa_uses_current_federal_routes_and_copies_nested_input(qa, monkeypatch):
    """Verify mapping authority and caller-owned itemized input."""
    from tenforty.mappings import NATURAL_TO_NODES

    itemized = {"regular_tax": 12.0, "amt": 10.0}
    answer = qa(
        0.0,
        federal_itemized=itemized,
        qa_outputs=("us_form_6251_ItemizedAmtDifference",),
    )
    assert itemized == {"regular_tax": 12.0, "amt": 10.0}
    assert answer["point"] == {"n": "2", "d": "1"}
    monkeypatch.setitem(
        NATURAL_TO_NODES,
        "w2_income",
        [*NATURAL_TO_NODES["w2_income"], "us_test_absent_wage_carrier"],
    )
    with pytest.raises(GraphInputError) as error:
        qa(0.0, w2_income=1.0, qa_outputs=("us_1040_L1a_wages",))
    assert error.value.code == "unknown_input"
    assert error.value.stage == "prepare"


def test_private_native_payload_cap_precedes_graph_load(native_qa):
    """An oversized native request fails before parsing the provided graph."""
    with pytest.raises(GraphResourceError) as error:
        native_qa._qa_natural_federal("", " " * (64 * 1024 + 1))
    assert error.value.stage == "prepare"
    assert error.value.node is None


def test_acknowledged_model_refuses_state_only_dependents(qa):
    """Acknowledgment preserves provenance limits without admitting state fields."""
    model = TaxReturnInput(dependent_exemptions=1)
    with pytest.raises(ValueError, match="federal"):
        qa(0.0, qa_model=model, qa_acknowledge_normalized=True)


def test_python_bracket_bounds_preserve_binary64_bits(qa):
    """A one-point bracket must test its original finite binary64 value."""
    bits = "402b7d4b72f0aa68"
    bound = struct.unpack(">d", bytes.fromhex(bits))[0]
    answer = qa(bound, qa_bounds=(bound, bound), qa_outputs=("us_1040_L1a_wages",))
    assert answer["result"]["bits"] == bits
    assert answer["trials"] == 1
    assert answer["replays"] == 1


@pytest.mark.parametrize("year", [2024, 2025])
def test_ms_single_wage_candidate_fans_out_and_replays(qa, year):
    """MS wages, Medicare wages, and activated SE wages share the candidate."""
    outcome = qa(
        18.0,
        year=year,
        state="MS",
        allow_unvalidated=year == 2025,
        w2_income=8.0,
        self_employment_income=2.0,
        qa_bounds=(0.0, 12.0),
        qa_outputs=(
            "ms_80105_L38_wages",
            "us_form_8959_L1_medicare_wages",
            "us_schedule_se_L5_w2_ss_wages",
        ),
    )
    assert outcome["result"]["bits"] == struct.pack(">d", 6.0).hex()
    assert outcome["result"]["residual"] == {"n": "0", "d": "1"}
    assert outcome["trials"] == 3
    assert outcome["replays"] == 1


def test_ms_se_candidate_recomputes_wage_activation_and_replay_budget(qa):
    """At nonzero SE, raw business income plus SE wages equals SE plus W-2."""
    inputs = dict(
        year=2024,
        state="MS",
        w2_income=10.0,
        for_input="self_employment_income",
        qa_bounds=(0.0, 4.0),
        qa_outputs=("ms_80105_L39_business_income", "us_schedule_se_L5_w2_ss_wages"),
    )
    outcome = qa(12.0, **inputs)
    assert outcome["result"]["bits"] == struct.pack(">d", 2.0).hex()
    assert outcome["trials"] == 3
    assert outcome["replays"] == 1
    with pytest.raises(GraphResourceError) as failure:
        qa(12.0, qa_work=outcome["work_before_replay"], **inputs)
    assert failure.value.stage == "replay"


def test_ms_qss_qualified_axis_replays_original_ordinary_lift(qa):
    """False is supplied and the qualified overlay does not replace ordinary."""
    from tenforty.state_facts import MS

    outcome = qa(
        2.0,
        year=2024,
        state="MS",
        filing_status="Widow(er)",
        state_facts=MS(head_of_family_eligible=False),
        ordinary_dividends=2.0,
        qualified_dividends=10.0,
        for_input="qualified_dividends",
        qa_bounds=(-0.0, 4.0),
        qa_outputs=("ms_80105_L44_dividend_income",),
    )
    assert outcome["result"]["bits"] == "8000000000000000"
    assert outcome["result"]["residual"] == {"n": "0", "d": "1"}
    assert outcome["trials"] == 1
    assert outcome["replays"] == 1


def test_ms_joint_candidate_cannot_choose_owner_after_valid_preflight(qa):
    """Fixed, valid actual columns do not identify who earns the candidate.

    A state-dependent output is refused for ownership. A federal-only output
    goes ahead (option D, Mike's decision of 2026-12-19): the starting income
    is accepted, and a candidate away from it breaks the fixed AGI split.
    """
    from tenforty.state_facts import MS

    args = dict(
        year=2024,
        state="MS",
        filing_status="Married/Joint",
        w2_income=10.0,
        state_facts=MS(
            taxpayer_adjusted_gross_income=10, spouse_adjusted_gross_income=0
        ),
        qa_bounds=(10.0, 10.0),
    )
    with pytest.raises(GraphInputError) as ownership:
        qa(10.0, **args, qa_outputs=("ms_80105_L38_wages",))
    assert ownership.value.code == "planning_needs_owner"
    assert ownership.value.identifier == "ms_perturbation_ownership"
    accepted = qa(10.0, **args, qa_outputs=("us_1040_L1a_wages",))
    assert accepted["replays"] == 1
    moved = args | {"qa_bounds": (10.0, 20.0)}
    with pytest.raises(GraphInputError) as broken:
        qa(20.0, **moved, qa_outputs=("us_1040_L1a_wages",))
    assert broken.value.code == "invariant_failed"
    assert broken.value.identifier == "ms_agi_fact_consistency"


@pytest.mark.parametrize("year", [2024, 2025])
def test_separation_truth_table_matches_native_preparation(qa, year):
    """Compare tri-state answers in Python, the public graph and the native point."""
    from itertools import product

    from tenforty import evaluate_return
    from tenforty.models import separate_parent_route

    answers = (None, False, True)
    base = dict(year=year, filing_status="Married/Sep", w2_income=20000)
    for eligible, children, apart, agreement, homes in product(
        answers, (None, 0, 1), answers, answers, answers
    ):
        facts = base | dict(
            eitc_eligible=eligible,
            num_eitc_children=children,
            apart_last_six_months=apart,
            separation_agreement_or_decree=agreement,
            separate_homes_at_year_end=homes,
        )
        model = TaxReturnInput(**facts)
        route = separate_parent_route(children, apart, agreement, homes)
        credit = evaluate_return(**facts).federal_earned_income_credit
        query = facts | dict(output="federal_earned_income_credit")
        if model.missing_eic_fact:
            assert credit is None, facts
            with pytest.raises(GraphInputError) as exc:
                qa(0.0, **query)
            assert exc.value.code == "required_fact"
            assert exc.value.identifier == model.missing_eic_fact, facts
        else:
            assert credit is not None
            assert (credit > 0) == (
                eligible is True and route in ("apart", "document")
            ), facts
            # Structural round trip. No independent dollar assertion here.
            assert qa(credit, **query)["point"] == {"n": str(int(credit)), "d": "1"}, (
                facts
            )

"""Independent Astra review witnesses; facts must resolve actual MS columns.

Evidence: ms-pr447-review-independent.md, source-only /root/ms447_source,
2026-11-05; official MS80-105 page2 and80-100 pp.5-7/22/27, IRS QSS rules.
"""

import json
import math

import pytest
from pydantic import ValidationError

from tenforty import (
    evaluate_return,
    evaluate_returns,
    marginal_rate,
    marginal_rates,
    solve_for_income,
    state_facts,
)
from tenforty.backends import graph as graph_backend
from tenforty.backends.graph import _load_resolved_graph
from tenforty.graphlib import FilingStatus, Runtime
from tenforty.models import UnsupportedInputError

from .fixtures.ms_scope import assert_ms_scope_refusal, ms_auto_refuses, ms_kwargs

pytestmark = pytest.mark.requires_graph


def _joint(taxpayer=41611, spouse=20000, state_wages=None):
    return state_facts.MS(
        taxpayer_adjusted_gross_income=taxpayer,
        spouse_adjusted_gross_income=spouse,
        state_wages=state_wages,
    )


@pytest.mark.parametrize("backend", ["graph", "auto"])
@pytest.mark.parametrize(
    "taxpayer,agi,tax", [(41611, 61611, 1100), (41612, 61612, 1101)]
)
def test_independent_same_household_inputs_have_distinct_actual_column_facts(
    backend, taxpayer, agi, tax
):
    """Astra's identical61611.80 wages have two valid rounded-column returns."""

    def call():
        return evaluate_return(
            year=2025,
            state="MS",
            filing_status="Married/Joint",
            w2_income=61611.80,
            # W-2 box 16 equals box 1, so the line 38 reading is not reported.
            state_facts=_joint(taxpayer, state_wages=61611.80),
            **ms_kwargs(backend),
        )

    if ms_auto_refuses(backend, 2025):
        assert_ms_scope_refusal(call, 2025)
        return
    result = call()
    assert (
        result.state_adjusted_gross_income,
        result.state_taxable_income,
        result.state_total_tax,
    ) == (agi, agi - 16600, tax)
    assert [a.id for a in result.assumptions] == [
        "federal.form_8959.line_1.w2_box_1_used_as_box_5"
    ]


@pytest.mark.parametrize(
    "missing", ["taxpayer_adjusted_gross_income", "spouse_adjusted_gross_income"]
)
def test_each_actual_column_fact_is_required(missing):
    """Neither column may be silently reconstructed from the household."""
    supplied = {
        "taxpayer_adjusted_gross_income": 41611,
        "spouse_adjusted_gross_income": 20000,
    }
    supplied.pop(missing)
    with pytest.raises(UnsupportedInputError, match=missing):
        evaluate_return(
            year=2025,
            state="MS",
            filing_status="Married/Joint",
            w2_income=61611.8,
            state_facts=state_facts.MS(**supplied),
            **ms_kwargs("graph"),
        )


@pytest.mark.parametrize("offset", [-7, 7])
def test_source_derived_per_entry_validity_bound_is_inclusive(offset):
    """Seven supported entries each permit at most one dollar of discrepancy."""
    result = evaluate_return(
        year=2025,
        state="MS",
        filing_status="Married/Joint",
        w2_income=61611.8,
        state_facts=_joint(41612 + offset),
        **ms_kwargs("graph"),
    )
    assert result.state_adjusted_gross_income == 61612 + offset


@pytest.mark.parametrize("backend", ["auto", "graph"])
@pytest.mark.parametrize("offset", [-8, 8])
@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
def test_inconsistent_columns_refuse_the_whole_batch_before_results(
    backend, offset, on_error
):
    """The validity check applies to every row, even if an earlier row is valid."""

    def call():
        return evaluate_returns(
            year=2025,
            state="MS",
            filing_status="Married/Joint",
            w2_income=[61612 + offset, 61611.8],
            state_facts=_joint(41612 + offset),
            **ms_kwargs(backend),
            mode="zip",
            on_error=on_error,
        )

    if ms_auto_refuses(backend, 2025):
        assert_ms_scope_refusal(call, 2025)
        return
    with pytest.raises(UnsupportedInputError, match="rounding") as caught:
        call()
    assert caught.value.code == "invariant_failed"
    assert caught.value.identifier == "ms_agi_fact_consistency"


@pytest.mark.parametrize("backend", ["auto", "graph"])
@pytest.mark.parametrize(
    "eligible,dependents,taxable,tax",
    [(False, 0, 41700, 1395), (False, 1, 40200, 1329), (True, 1, 37100, 1192)],
)
def test_qss_uses_explicit_ms_qualification(
    backend, eligible, dependents, taxable, tax
):
    """Independent QSS exception and original valid HoF arithmetic."""

    def call():
        return evaluate_return(
            year=2025,
            state="MS",
            filing_status="Widow(er)",
            w2_income=50000,
            num_dependents=dependents,
            num_ctc_dependents=0,
            **ms_kwargs(backend),
            state_facts=state_facts.MS(head_of_family_eligible=eligible),
        )

    if ms_auto_refuses(backend, 2025):
        assert_ms_scope_refusal(call, 2025)
        return
    result = call()
    assert (result.state_taxable_income, result.state_total_tax) == (taxable, tax)


@pytest.mark.parametrize("backend", ["auto", "graph"])
@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
def test_qss_needs_qualification_even_with_a_positive_dependent_count(
    backend, on_error
):
    """A dependent count cannot establish the residence/household conditions."""

    def call():
        return evaluate_returns(
            year=2025,
            state="MS",
            filing_status="Widow(er)",
            w2_income=50000,
            num_dependents=1,
            **ms_kwargs(backend),
            on_error=on_error,
        )

    if ms_auto_refuses(backend, 2025):
        assert_ms_scope_refusal(call, 2025)
        return
    with pytest.raises(UnsupportedInputError, match="head_of_family_eligible"):
        call()


@pytest.mark.parametrize("dependents", [-1, 0])
def test_head_of_family_true_requires_an_actual_dependent(dependents):
    """A supplied qualification cannot synthesize a dependency exemption.

    A negative count never reaches the graph's own ms_80105_Dependents domain
    check (fact_value_domain): the public model refuses it first.
    """
    expected = ValidationError if dependents < 0 else UnsupportedInputError
    with pytest.raises(expected) as failure:
        evaluate_return(
            year=2025,
            state="MS",
            filing_status="Widow(er)",
            w2_income=50000,
            num_dependents=dependents,
            state_facts=state_facts.MS(head_of_family_eligible=True),
            **ms_kwargs("graph"),
        )
    if dependents < 0:
        assert failure.value.errors()[0]["loc"] == ("num_dependents",)
    else:
        assert failure.value.code == "invariant_failed"
        assert failure.value.identifier == "ms_head_of_family_dependent"
        assert "num_dependents" in str(failure.value)


@pytest.mark.parametrize(
    "output", ["total_tax", "state_total_tax", "ms_80105_L21_tax_after_credits"]
)
@pytest.mark.parametrize("operation", ["gradient", "gradients", "solve"])
def test_household_income_state_sensitivities_need_perturbation_ownership(
    output, operation
):
    """Two baseline AGIs do not identify the owner of a hypothetical income change."""
    args = dict(
        year=2025,
        state="MS",
        filing_status="Married/Joint",
        w2_income=61611.8,
        state_facts=_joint(),
        output=output,
    )
    with pytest.raises(UnsupportedInputError, match="which spouse"):
        if operation == "gradient":
            marginal_rate(**args, wrt="w2_income", allow_unvalidated=True)
        elif operation == "gradients":
            marginal_rates(**args, allow_unvalidated=True)
        else:
            solve_for_income(
                **args, target_tax=10000, for_input="w2_income", allow_unvalidated=True
            )


def test_explicit_federal_only_sensitivity_remains_available():
    """The refusal is about state ownership, not federal income sensitivity."""
    args = dict(
        year=2025,
        filing_status="Married/Joint",
        w2_income=61611.8,
        output="federal_total_tax",
    )
    assert marginal_rate(
        **args, state="MS", state_facts=_joint(), allow_unvalidated=True
    ) == marginal_rate(**args, allow_unvalidated=True)


@pytest.mark.parametrize("backend", ["auto", "graph"])
@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
def test_scalar_inconsistent_columns_are_never_masked(backend, on_error):
    """Scalar error policy cannot hide an invalid state fact sum."""

    def call():
        return evaluate_return(
            year=2025,
            state="MS",
            filing_status="Married/Joint",
            w2_income=61611.8,
            state_facts=_joint(41620),
            **ms_kwargs(backend),
            on_error=on_error,
        )

    if ms_auto_refuses(backend, 2025):
        assert_ms_scope_refusal(call, 2025)
        return
    with pytest.raises(UnsupportedInputError, match="rounding") as caught:
        call()
    assert caught.value.code == "invariant_failed"
    assert caught.value.identifier == "ms_agi_fact_consistency"


@pytest.mark.parametrize("operation", ["gradient", "gradients", "solve"])
def test_each_federal_only_operation_remains_available(operation):
    """State ownership refusal does not block an explicit federal-only question."""
    args = dict(
        year=2025,
        filing_status="Married/Joint",
        w2_income=61611.8,
        output="federal_total_tax",
    )
    ms_args = args | dict(state="MS", state_facts=_joint())
    if operation == "gradient":
        assert marginal_rate(**ms_args, allow_unvalidated=True) == marginal_rate(
            **args, allow_unvalidated=True
        )
    elif operation == "gradients":
        assert (
            marginal_rates(**ms_args, allow_unvalidated=True)["w2_income"]
            == marginal_rates(**args, allow_unvalidated=True)["w2_income"]
        )
    else:
        target = evaluate_return(
            year=2025,
            filing_status="Married/Joint",
            w2_income=61611.8,
            backend="graph",
        ).federal_total_tax
        solved = solve_for_income(
            **ms_args, target_tax=target, for_input="w2_income", allow_unvalidated=True
        )
        assert evaluate_return(
            year=2025,
            filing_status="Married/Joint",
            w2_income=solved,
            backend="graph",
        ).federal_total_tax == pytest.approx(target, abs=0.01)


@pytest.mark.parametrize("backend", ["auto", "graph"])
def test_both_column_facts_and_qss_qualification_project_in_one_batch(
    monkeypatch, backend
):
    """Reuse independent joint/QSS/Single outcomes without leaking facts across statuses."""
    calls = []
    lower_facts = graph_backend._fact_node_values

    def capture(tax_input):
        nodes = lower_facts(tax_input)
        calls.extend(
            (node, tax_input.filing_status.value, value)
            for node, value in nodes.items()
        )
        return nodes

    monkeypatch.setattr(graph_backend, "_fact_node_values", capture)

    def call():
        return evaluate_returns(
            year=2025,
            state="MS",
            filing_status=["Married/Joint", "Widow(er)", "Single"],
            w2_income=[61611.8, 50000, 50000],
            **ms_kwargs(backend),
            mode="zip",
            state_facts=state_facts.MS(
                taxpayer_adjusted_gross_income=41611,
                spouse_adjusted_gross_income=20000,
                head_of_family_eligible=False,
            ),
        )

    if ms_auto_refuses(backend, 2025):
        assert_ms_scope_refusal(call, 2025)
        assert calls == []
        return
    frame = call()
    assert frame["state_total_tax"].to_list() == [1100, 1395, 1395]
    assert set(calls) == {
        ("ms_80105_TaxpayerAGI", "Married/Joint", 41611),
        ("ms_80105_SpouseAGI", "Married/Joint", 20000),
        ("ms_80105_HeadOfFamilyEligible", "Widow(er)", False),
    }
    echoes = frame["state_facts"].to_list()
    assert len(set(echoes)) == 1
    assert json.loads(echoes[0]) == {
        "state": "MS",
        "taxpayer_adjusted_gross_income": 41611,
        "spouse_adjusted_gross_income": 20000,
        "head_of_family_eligible": False,
    }


@pytest.mark.parametrize("backend", ["auto", "graph"])
@pytest.mark.parametrize("explicit", [None, True, False])
def test_hoh_resident_dependent_baseline_and_parent_elsewhere_override(
    explicit, backend
):
    """SOL-36: archived resident-HoF1192 versus Single-with-dependent1329."""
    facts = (
        state_facts.MS(state_wages=50000)
        if explicit is None
        else state_facts.MS(head_of_family_eligible=explicit, state_wages=50000)
    )

    def call():
        return evaluate_return(
            year=2025,
            state="MS",
            filing_status="Head_of_House",
            w2_income=50000,
            num_dependents=1,
            num_ctc_dependents=0,
            state_facts=facts,
            **ms_kwargs(backend),
        )

    if ms_auto_refuses(backend, 2025):
        assert_ms_scope_refusal(call, 2025)
        return
    result = call()
    assert (result.state_taxable_income, result.state_total_tax) == (
        (40200, 1329) if explicit is False else (37100, 1192)
    )
    assert [a.id for a in result.assumptions] == [
        "federal.form_2441.care_credit_excluded",
        "federal.form_8959.line_1.w2_box_1_used_as_box_5",
        "federal.schedule_eic.undetermined",
    ]


@pytest.mark.parametrize(
    "year,wages,taxable,tax",
    [
        (2024, 20000, 8600, 0),
        (2024, 50000, 38600, 1344),
        (2024, 150000, 138600, 6044),
        (2025, 20000, 8600, 0),
        (2025, 50000, 38600, 1258),
        (2025, 150000, 138600, 5658),
    ],
)
def test_retained_zero_dependent_literal_hof_components_are_raw_only(
    year, wages, taxable, tax
):
    """Original blind literal-box arithmetic; NOT legally valid-return evidence."""
    runtime = Runtime(
        _load_resolved_graph(year), FilingStatus.from_str("head_of_household")
    )
    runtime.set("ms_80105_L38_wages", wages)
    assert runtime.eval("ms_80105_L16_ms_taxable_income") == taxable
    assert runtime.eval("ms_80105_L21_tax_after_credits") == tax


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("output", ["total_tax", "state_total_tax"])
@pytest.mark.parametrize("operation", ["gradient", "solve"])
@pytest.mark.parametrize("request_kind", ["scalar", "zip_rows"])
@pytest.mark.parametrize(
    "alias",
    [
        "w2_income",
        "L1a_wages",
        "us_1040_L1a_wages",
        "us_form_8959_L1_medicare_wages",
        "schedule_se_ss_wages",
        "us_schedule_se_L5_w2_ss_wages",
        "ms_80105_L38_wages",
        "taxable_interest",
        "L2b_taxable_interest",
        "us_1040_L2b_taxable_interest",
        "ordinary_dividends",
        "L3b_ordinary_dividends",
        "qualified_dividends",
        "L3a_qualified_dividends",
        "short_term_capital_gains",
        "us_schedule_d_L1a_short_term_totals",
        "long_term_capital_gains",
        "us_schedule_d_L8a_long_term_totals",
        "self_employment_income",
        "us_schedule_1_L3_business_income",
        "rental_income",
        "us_schedule_1_L5_rental_income",
    ],
)
def test_income_aliases_cannot_bypass_joint_ownership(
    year, output, operation, request_kind, alias
):
    """Astra v2 alias regression; structural refusal, no expected tax snapshot.

    Sensitivity/solve APIs are scalar. Zip coverage feeds each vectorized
    return's inputs through those same public operations.
    """
    args = dict(year=year, state="MS", filing_status="Married/Joint", w2_income=61611.8)
    if request_kind == "zip_rows":
        frame = evaluate_returns(
            **(args | {"w2_income": [61611.8, 61612.8]}),
            mode="zip",
            state_facts=_joint(),
            backend="graph",
            allow_unvalidated=True,
        )
        rows = frame.select(list(args)).to_dicts()
    else:
        rows = [args]
    for row in rows:
        with pytest.raises(UnsupportedInputError, match="which spouse"):
            if operation == "gradient":
                marginal_rate(
                    **row,
                    state_facts=_joint(),
                    output=output,
                    wrt=alias,
                    allow_unvalidated=True,
                )
            else:
                solve_for_income(
                    **row,
                    state_facts=_joint(),
                    output=output,
                    target_tax=5000,
                    for_input=alias,
                    allow_unvalidated=True,
                )


@pytest.mark.parametrize("alias", ["w2_income", "L1a_wages", "us_1040_L1a_wages"])
@pytest.mark.parametrize("operation", ["gradient", "solve"])
def test_federal_only_wage_aliases_remain_supported(alias, operation):
    """The alias guard must preserve explicit federal-only operations."""
    args = dict(
        year=2025,
        filing_status="Married/Joint",
        w2_income=61611.8,
        output="federal_total_tax",
    )
    ms_args = args | dict(state="MS", state_facts=_joint())
    if operation == "gradient":
        assert marginal_rate(
            **ms_args, wrt=alias, allow_unvalidated=True
        ) == marginal_rate(**args, wrt=alias, allow_unvalidated=True)
    else:
        target = evaluate_return(
            year=2025,
            filing_status="Married/Joint",
            w2_income=61611.8,
            backend="graph",
        ).federal_total_tax
        solved = solve_for_income(
            **ms_args, target_tax=target, for_input=alias, allow_unvalidated=True
        )
        federal = solve_for_income(
            **args, target_tax=target, for_input=alias, allow_unvalidated=True
        )
        if alias != "w2_income":
            assert solved == federal
            return

        # A natural income must also satisfy the fixed Mississippi AGI
        # columns. The federal-only plateau starts outside their range.
        def replay(wages):
            return evaluate_return(
                year=2025,
                filing_status="Married/Joint",
                state="MS",
                state_facts=_joint(),
                w2_income=wages,
                allow_unvalidated=True,
            ).federal_total_tax

        assert solved > federal
        assert replay(solved) == target
        with pytest.raises(UnsupportedInputError, match="rounding"):
            replay(math.nextafter(solved, 0))


def test_resolved_graph_rejects_manifest_identity_mismatch(tmp_path, monkeypatch):
    """Valid graph JSON with different bytes must not use an old sidecar."""
    source = graph_backend._forms_dir()
    graph_path = source / "us_tax_graph_2025.json"
    manifest_path = graph_path.with_suffix(".manifest.json")
    if manifest_path.exists():
        (tmp_path / manifest_path.name).write_bytes(manifest_path.read_bytes())
    else:
        (tmp_path / manifest_path.name).write_text(
            json.dumps({"graph_sha256": "0" * 64}), encoding="utf-8"
        )
    (tmp_path / graph_path.name).write_bytes(graph_path.read_bytes() + b"\n")
    monkeypatch.setattr(graph_backend, "_forms_dir", lambda: tmp_path)
    graph_backend._load_resolved_graph_snapshot.cache_clear()
    try:
        with pytest.raises(ValueError, match="graph/manifest identity"):
            _load_resolved_graph(2025)
    finally:
        graph_backend._load_resolved_graph_snapshot.cache_clear()

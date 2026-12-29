"""MA Form 1 line 27 rule/structure checks, not generated tax snapshots.

Zero tax and inclusive qualification transcribe the official NTS instruction.
Positive-side checks assert structure, not an independently derived tax amount.
2024 instructions PDF pp.12-13 and 2025 pp.13-14, retrieved 2026-10-02:
https://www.mass.gov/doc/2024-form-1-instructions/download
https://www.mass.gov/doc/2025-form-1-instructions/download
Raw worksheet facts use the form's income decomposition. Line 10 is built from
the federal income lines (b72.39); see tests/ma_form1_income_test.py.
The worksheet (b72.40) adds Schedule B line 35 and Schedule D line 19 to
line 10. Facts the worksheet cannot place exactly (raw-only federal lines,
carryovers, tax-exempt interest, the raw collectibles bucket) still disable
No Tax Status: a capability restriction, not a statutory denial.
Independent mixed-income figures: tests/ma_form1_worksheets_test.py.
"""

import json

import pytest

from tenforty import evaluate_return, evaluate_returns
from tenforty.backends.graph import GraphBackend, _load_resolved_graph
from tenforty.graphlib import FilingStatus, Graph, Runtime
from tenforty.models import TaxReturnInput
from tests.parity.state_parity_policy import SIGNATURES

from .fixtures.graph_json import literal

pytestmark = pytest.mark.requires_graph

# Federal facts the line 27 worksheet places exactly: the lines the public
# natural inputs lower to.
WORKSHEET_CAPITAL_FACTS = {
    "us_schedule_d_L1a_short_term_totals",
    "us_schedule_d_L8a_long_term_totals",
}
# Schedule D lines 18 and 19 are parts of line 8a, never amounts of their own:
# a positive one comes with at least as much line 8a gain, which the worksheet
# places, and neither can be negative.
LONG_TERM_GAIN_PARTS = {
    "us_schedule_d_L18_collectibles_28_rate_gain",
    "us_schedule_d_L19_unrecaptured_section_1250_gain",
}
WORKSHEET_ORDINARY_FACTS = {
    "us_schedule_1_L5_rental_income",
    "us_schedule_1_L8z_other_income",
    # Retirement and unemployment income: taxable IRA and pension amounts
    # reach Form 1 line 4, unemployment line 8a, and Social Security is
    # excluded (instructions line 27). retirement_income_test.py covers them.
    "us_1040_L4a_ira_distributions_gross",
    "us_1040_L4b_ira_distributions_taxable",
    "us_1040_L5a_pensions_gross",
    "us_1040_L5b_pensions_taxable",
    "us_1040_L6a_social_security_gross",
    "us_schedule_1_L7_unemployment",
}


def _runtime(year=2024, status="single", wages=8_000, **facts):
    runtime = Runtime(_load_resolved_graph(year), FilingStatus.from_str(status))
    runtime.set("us_1040_L1a_wages", wages)
    for name, value in facts.items():
        runtime.set(f"ma_1_{name}", value)
    return runtime


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "status,threshold",
    [("Single", 8_000), ("Married/Joint", 16_400), ("Head_of_House", 14_400)],
)
@pytest.mark.parametrize("offset", [-1, -0.01, 0, 0.01, 1])
def test_no_tax_status_includes_the_agi_threshold(year, status, threshold, offset):
    """Qualification includes equality on both public evaluation paths.

    Wages enter line 3 in whole dollars (Whole Dollar Method Required), so
    one cent above the threshold is the threshold and still qualifies. A
    dollar above, No Tax Status fails and line 28 is positive, but the
    Limited Income Credit worksheet (line 3 is $1, so line 5 is $0) credits
    all of it: the public total after line 29 stays 0.
    """
    inputs = dict(
        year=year, state="MA", filing_status=status, w2_income=threshold + offset
    )
    scalar = evaluate_return(**inputs, backend="graph", allow_unvalidated=True)
    batch = evaluate_returns(
        **inputs, backend="graph", mode="zip", allow_unvalidated=True
    )
    assert batch["state_total_tax"][0] == scalar.state_total_tax
    assert scalar.state_total_tax == 0
    runtime, _ = GraphBackend()._create_evaluator(TaxReturnInput(**inputs))
    assert runtime.eval("ma_1_L27_no_tax_status") == (1 if offset < 0.5 else 0)
    if offset >= 0.5:
        assert runtime.eval("ma_1_L28_ma_total_tax") > 0
        assert runtime.eval("ma_1_L29_limited_income_credit") == runtime.eval(
            "ma_1_L28_ma_total_tax"
        )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("status", ["married_separate", "qualifying_widow"])
def test_unestablished_or_ineligible_status_is_not_granted_nts(year, status):
    """MFS and unresolved QW mapping do not receive No Tax Status."""
    runtime = _runtime(year, status, wages=10_000)
    assert runtime.eval("ma_1_L27_no_tax_status") == 0
    assert runtime.eval("ma_1_L28_ma_total_tax") > 0


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "status,base", [("married_joint", 16_400), ("head_of_household", 14_400)]
)
@pytest.mark.parametrize("dependents", [0, 1, 2, 7])
def test_joint_and_hoh_threshold_uses_statutory_dependent_dollars(
    year, status, base, dependents
):
    """Each dependent raises the eligible status threshold by $1,000."""
    runtime = _runtime(year, status, base + 1_000 * dependents, Dependents=dependents)
    assert runtime.eval("ma_1_L27_no_tax_status") == 1
    runtime.set("us_1040_L1a_wages", base + 1_000 * dependents + 1)
    assert runtime.eval("ma_1_L27_no_tax_status") == 0


def test_single_has_no_dependent_threshold_increment():
    """The Single threshold remains $8,000 regardless of dependents."""
    assert _runtime(wages=8_001, Dependents=7).eval("ma_1_L27_no_tax_status") == 0


def test_ordinary_deductions_are_not_the_eligible_schedule_y_subset():
    """Only the worksheet's eligible Schedule Y deductions reduce AGI."""
    ordinary = _runtime(wages=8_001, L16_ma_deductions=5_000)
    eligible = _runtime(wages=8_001, NTS_ScheduleY=1)
    assert ordinary.eval("ma_1_L27_no_tax_status") == 0
    assert eligible.eval("ma_1_L27_no_tax_status") == 1


def test_abandoned_building_addback_precedes_the_worksheet_floor():
    """The renovation addback enters before worksheet line 1 is floored."""
    assert _runtime(wages=8_000, NTS_Addback=1).eval("ma_1_L27_no_tax_status") == 0
    assert (
        _runtime(wages=-1_000, NTS_Addback=2_000).eval("ma_1_NTS_FivePercentIncome")
        == 1_000
    )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("node", ["L23b_collectibles_gains"])
@pytest.mark.parametrize("amount", [-100, 100])
def test_non_derivable_raw_capital_facts_disable_nts(year, node, amount):
    """The raw collectibles bucket does not certify pre-exemption income.

    Lines 20, 23a and 24 now derive from federal facts through Schedules B and
    D (b72.6); those facts disable NTS at their source (see below).
    """
    runtime = _runtime(year, wages=7_500, **{node: amount})
    assert runtime.eval("ma_1_L27_no_tax_status") == 0


@pytest.mark.parametrize("year", [2024, 2025])
def test_long_term_gains_are_not_silently_zeroed(year):
    """A federal long-term gain reaches line 24 and its 5% tax, without NTS."""
    runtime = _runtime(year, wages=7_500)
    runtime.set("us_schedule_d_L8a_long_term_totals", 1_000)
    assert runtime.eval("ma_1_L27_no_tax_status") == 0
    assert runtime.eval("ma_1_L24_long_term_gains") == 1_000
    # Structure: the line 22 table row (line 21 under $24,000) plus Schedule
    # D line 22, 5% of line 24 in whole dollars.
    line_21 = runtime.eval("ma_1_L21_combined_income")
    row_midpoint = (line_21 - 1) // 50 * 50 + 25
    assert runtime.eval("ma_1_L28_ma_total_tax") == pytest.approx(
        round(0.05 * row_midpoint) + 50
    )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("amount", [-100, 100])
def test_every_unmodelled_investment_fact_disables_nts(year, amount):
    """Raw federal facts the worksheet cannot place cannot bypass the guard.

    Schedule D lines other than 1a and 8a include federal carryovers, which
    are not the Massachusetts carryover.
    """
    graph = _load_resolved_graph(year)
    capital_names = {
        name
        for name in graph.input_names()
        if name.startswith("us_schedule_d_")
        and name not in WORKSHEET_CAPITAL_FACTS | LONG_TERM_GAIN_PARTS
    }
    assert len(capital_names) == 13
    for name in capital_names:
        runtime = _runtime(year, wages=7_500)
        runtime.set(name, amount)
        assert runtime.eval("ma_1_L27_no_tax_status") == 0, name


@pytest.mark.parametrize("year", [2024, 2025])
def test_signed_capital_cancellation_does_not_enable_nts(year):
    """Within-schedule cancellation of an unmodelled raw fact hides nothing."""
    federal = _runtime(year, wages=7_500)
    federal.set("us_schedule_d_L1a_short_term_totals", 100)
    federal.set("us_schedule_d_L1b_short_term_basis_reported", -100)
    assert federal.eval("us_schedule_d_L7_net_short_term") == 0
    assert federal.eval("ma_1_L27_no_tax_status") == 0


@pytest.mark.parametrize("year", [2024, 2025])
def test_general_mixed_income_no_tax_status(year):
    """The statutory zero-tax rule includes a simple qualifying mixed return.

    Formerly the strict-xfail witness for tenforty-b72.40. The same return is
    scenario S1 of the independent derivation in
    docs/validation/derivations/ma-2024-2025-worksheets.md (worksheet line 7
    7,600; line 27 qualifies; line 28 = 0).
    """
    # AGI worksheet (2024 p.12 / 2025 p.13): 7500 wage income + B35 ordinary
    # dividends 100 = 7600; no losses, carryovers, or excess exemptions.
    # 7600 <= Single threshold 8000, hence line 27 requires line 28 = 0.
    result = evaluate_return(
        year=year,
        state="MA",
        filing_status="Single",
        w2_income=7_500,
        ordinary_dividends=100,
        backend="graph",
        allow_unvalidated=True,
    )
    assert result.state_total_tax == 0


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("amount", [-100, 100])
def test_unsupported_ordinary_facts_disable_nts_individually(year, amount):
    """Federal net income cannot certify the supported W-2-only domain."""
    graph = _load_resolved_graph(year)
    ordinary_names = {
        name for name in graph.input_names() if name.startswith("us_schedule_1_")
    }
    ordinary_lines = {
        "L1b",
        "L1c",
        "L1d",
        "L1e",
        "L1f",
        "L1g",
        "L1h",
        "L1i",
        "L4a",
        "L4b",
        "L5a",
        "L5b",
        "L6a",
        "L6b",
    }
    ordinary_names |= {
        name
        for name in graph.input_names()
        if name.startswith("us_1040_") and name.split("_")[2] in ordinary_lines
    }
    ordinary_names -= WORKSHEET_ORDINARY_FACTS
    assert ordinary_names
    for name in ordinary_names:
        runtime = _runtime(year, wages=7_500)
        runtime.set(name, amount)
        assert runtime.eval("us_1040_NonWageIncomeMagnitude") > 0, name
        assert runtime.eval("ma_1_L27_no_tax_status") == 0, name


@pytest.mark.parametrize("year", [2024, 2025])
def test_federal_ira_deduction_cannot_create_ma_no_tax_status(year):
    """Instructions 2024 p.10 / 2025 p.12 disallow MA IRA deductions."""
    runtime = _runtime(year, wages=8_100)
    runtime.set("us_schedule_1_L20_ira_deduction", 200)
    assert runtime.eval("us_1040_L11_agi") == 7_900
    assert runtime.eval("ma_1_L27_no_tax_status") == 0
    # Line 10 is built from income lines, so the IRA deduction never reaches it
    # (b72.39); line 11 is 7.65% of wages under the $2,000 cap, in whole
    # dollars (619.65 -> 620), and line 22 is the table row holding line 21.
    assert runtime.eval("ma_1_L10_ma_total_income") == 8_100
    line_21 = 8_100 - 620 - 4_400
    assert runtime.eval("ma_1_L21_combined_income") == line_21
    row_midpoint = (line_21 - 1) // 50 * 50 + 25
    assert runtime.eval("ma_1_L28_ma_total_tax") == round(0.05 * row_midpoint)


@pytest.mark.parametrize("year", [2024, 2025])
def test_signed_adjustment_cancellation_does_not_enable_nts(year):
    """Zero net adjustments do not establish absence of unsupported facts."""
    runtime = _runtime(year, wages=7_500)
    runtime.set("us_schedule_1_L20_ira_deduction", 200)
    runtime.set("us_schedule_1_L21_student_loan_interest", -200)
    assert runtime.eval("us_schedule_1_L26_total_adjustments") == 0
    assert runtime.eval("us_1040_NonWageIncomeMagnitude") == 400
    assert runtime.eval("ma_1_L27_no_tax_status") == 0


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "node", ["us_schedule_1_L4_other_gains", "us_schedule_1_L8l_income_from_form_4797"]
)
def test_form_4797_loss_cannot_create_ma_no_tax_status(year, node):
    """Non-W-2 losses cannot lower the proxy into new NTS qualification."""
    runtime = _runtime(year, wages=8_800)
    runtime.set(node, -1_000)
    assert runtime.eval("us_1040_L11_agi") == 7_800
    assert runtime.eval("us_1040_NonWageIncomeMagnitude") == 1_000
    assert runtime.eval("ma_1_L27_no_tax_status") == 0


@pytest.mark.parametrize("year", [2024, 2025])
def test_computed_self_employment_adjustment_disables_nts(year):
    """An imported computed adjustment is guarded at its source form."""
    runtime = _runtime(year, wages=7_500)
    runtime.set("us_schedule_se_L2_business_profit", 1_000)
    assert runtime.eval("us_schedule_se_L11_se_tax_deduction") > 0
    assert runtime.eval("us_1040_NonWageIncomeMagnitude") > 0
    assert runtime.eval("ma_1_L27_no_tax_status") == 0


@pytest.mark.parametrize("year", [2024, 2025])
def test_capability_output_is_derived_without_counting_wages_twice(year):
    """Line 1z includes wages; only its non-1a source facts enter the guard."""
    runtime = _runtime(year, wages=7_500)
    assert runtime.eval("us_1040_NonWageIncomeMagnitude") == 0
    assert (
        "us_1040_NonWageIncomeMagnitude" not in _load_resolved_graph(year).input_names()
    )
    runtime.set("us_schedule_d_L1a_short_term_totals", 100)
    runtime.set("us_schedule_d_L1b_short_term_basis_reported", -100)
    assert runtime.eval("us_schedule_d_CapitalFactsMagnitude") == 200
    assert runtime.eval("us_1040_NonWageIncomeMagnitude") == 200
    assert runtime.eval("ma_1_L27_no_tax_status") == 0


def test_no_presence_or_duplicate_capital_worksheet_inputs():
    """The raw graph contract has no new presence or capital override fact."""
    assert not {
        "ma_1_NTS_ScheduleB35",
        "ma_1_NTS_HasScheduleB35",
        "ma_1_NTS_ScheduleD19",
    } & set(_load_resolved_graph(2024).input_names())


@pytest.mark.parametrize("year", [2024, 2025])
def test_recapture_and_installment_tax_survive_nts_with_the_credit_exception(year):
    """Special taxes survive qualification and allow only line 31 credits."""
    runtime = _runtime(
        year,
        L25_credit_recapture=123,
        L26_installment_sale_tax=45,
        L30_other_state_tax_credit=1_000,
        L31_other_credits=10,
    )
    assert runtime.eval("ma_1_L28_ma_total_tax") == 123 + 45
    assert runtime.eval("ma_1_L32_total_credits") == 10
    assert runtime.eval("ma_1_tax_after_credits") == 123 + 45 - 10
    assert runtime.eval("ma_1_L29_limited_income_credit") == 0
    empty = _runtime(
        year,
        L30_other_state_tax_credit=1_000,
        L31_other_credits=1_000,
    )
    assert empty.eval("ma_1_L32_total_credits") == 0
    assert empty.eval("ma_1_tax_after_credits") == 0


def test_qualification_is_computed_in_the_graph_with_a_negative_control():
    """Disabling computed qualification restores positive tax at the boundary."""
    graph = _load_resolved_graph(2024)
    assert "ma_1_L27_no_tax_status" not in graph.input_names()
    assert _runtime().eval("ma_1_L28_ma_total_tax") == 0
    model = json.loads(graph.to_json())
    node = next(
        node
        for node in model["nodes"].values()
        if node.get("name") == "ma_1_L27_no_tax_status"
    )
    node["op"] = literal(0.0)
    mutant = Runtime(
        Graph.from_json(json.dumps(model)), FilingStatus.from_str("single")
    )
    mutant.set("us_1040_L1a_wages", 8_000)
    assert mutant.eval("ma_1_L28_ma_total_tax") > 0


def test_resolved_nts_signature_is_removed_without_retiring_other_findings():
    """Resolving MA does not retire unrelated upstream defect signatures."""
    ids = {signature.finding_id for signature in SIGNATURES}
    assert "MA-NO-TAX-STATUS" not in ids
    assert {"NJ-OTS-THRESHOLD-BOUNDARY", "VA-OTS-BELOW-THRESHOLD"} <= ids


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "facts",
    [
        {"us_1040_L2b_taxable_interest": 100},
        {"us_1040_L3b_ordinary_dividends": 100},
        {"us_schedule_d_L1a_short_term_totals": 100},
        {"us_schedule_d_L8a_long_term_totals": 100},
        {"us_schedule_1_L5_rental_income": 100},
        {
            "us_schedule_1_L8z_other_income": 100,
            "ma_1_L9TaxableOther_taxable_other_income": 100,
        },
        {
            "us_schedule_1_L3_business_income": 100,
            "us_schedule_se_L2_business_profit": 100,
        },
    ],
)
def test_modelled_facts_enter_worksheet_line_7(year, facts):
    """Worksheet line 7 counts each modelled fact once, inclusive at $8,000.

    Line 1 (line 10) takes wages, business, rental and other 5% income (the
    Massachusetts-taxable part of Schedule 1 line 8z, a state fact); line 5
    (Schedule B line 35) interest, dividends and short-term gains; line 6
    (Schedule D line 19) long-term gains (2024 instructions pp.12-13, 2025
    pp.13-14). Single threshold $8,000.
    """
    for wages, qualifies in ((7_900, 1), (7_901, 0)):
        runtime = _runtime(year, wages=wages)
        for name, value in facts.items():
            runtime.set(name, value)
        assert runtime.eval("ma_1_L27_ws7") == wages + 100
        assert runtime.eval("ma_1_L27_no_tax_status") == qualifies


@pytest.mark.parametrize("year", [2024, 2025])
def test_long_term_loss_offsets_short_term_gain_before_the_worksheet(year):
    """Schedule B line 25 nets a long-term loss against a short-term gain.

    Short-term gain 100 and long-term loss 100: Schedule B line 35 and
    Schedule D line 19 are both 0, so worksheet line 7 is the wages alone.
    """
    runtime = _runtime(year, wages=7_500)
    runtime.set("us_schedule_d_L1a_short_term_totals", 100)
    runtime.set("us_schedule_d_L8a_long_term_totals", -100)
    assert runtime.eval("ma_1_L27_ws7") == 7_500
    assert runtime.eval("ma_1_L27_no_tax_status") == 1


@pytest.mark.parametrize("year", [2024, 2025])
def test_taxable_part_of_exempt_interest_enters_the_worksheet(year):
    """Only the other-state part of tax-exempt interest is in the worksheet.

    Schedule B line 1 includes Form 1040 line 2a; line 6a excludes U.S. and
    Massachusetts obligations, so only the other-state part is 5.0% income and
    reaches worksheet line 5 (Schedule B line 35). Tax-exempt interest is a
    placed fact and does not disable No Tax Status.
    """
    runtime = _runtime(year, wages=7_500)
    runtime.set("us_1040_L2a_tax_exempt_interest", 1_000)
    assert runtime.eval("ma_1_L27_ws7") == 7_500
    assert runtime.eval("ma_1_L27_no_tax_status") == 1
    runtime.set("ma_1_SchB_TaxableExempt", 400)
    assert runtime.eval("ma_1_SchB_L35") == 400
    assert runtime.eval("ma_1_L27_ws7") == 7_900
    assert runtime.eval("ma_1_L27_no_tax_status") == 1
    runtime.set("ma_1_SchB_TaxableExempt", 600)
    assert runtime.eval("ma_1_L27_ws7") == 8_100
    assert runtime.eval("ma_1_L27_no_tax_status") == 0

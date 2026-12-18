"""Prepared state itemized deductions, scoped to 2024 and 2025."""

import math

import pytest
from pydantic import ValidationError

from tenforty import evaluate_return, evaluate_returns, state_facts
from tenforty.models import (
    FederalItemized,
    LegacyItemizedDeductionsWarning,
    UnsupportedInputError,
    UnsupportedReturnError,
)

pytestmark = pytest.mark.requires_graph


def _return(state, year, **kwargs):
    return evaluate_return(
        year=year,
        state=state,
        filing_status="Single",
        w2_income=100_000,
        backend="graph",
        allow_unvalidated=True,
        **kwargs,
    )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", ["CA", "NC", "MD", "ME", "NY"])
@pytest.mark.parametrize(
    "expenses",
    [
        {"federal_itemized": FederalItemized(regular_tax=1000, amt=0)},
        {"federal_itemized": FederalItemized(regular_tax=0, amt=1000)},
        {"state_and_local_taxes": 1000},
    ],
)
def test_expenses_require_a_prepared_state_amount(state, year, expenses):
    """All three expense signals require state preparation, and zero is supplied."""
    with pytest.raises(UnsupportedInputError, match="itemized_deductions"):
        _return(state, year, **expenses)
    _return(
        state,
        year,
        state_facts=getattr(state_facts, state)(itemized_deductions=0),
        **expenses,
    )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", ["MD", "ME"])
def test_forced_federal_standard_exempts_the_prepared_state_amount(state, year):
    """The forced federal standard election waives the state input."""
    _return(state, year, standard_or_itemized="Standard", state_and_local_taxes=1000)


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", ["CA", "NC", "NY"])
def test_state_election_is_independent_of_forced_federal_standard(state, year):
    """CA, NC and NY can itemize independently of the federal election."""
    with pytest.raises(UnsupportedInputError, match="itemized_deductions"):
        _return(
            state, year, standard_or_itemized="Standard", state_and_local_taxes=1000
        )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("prepared", "salt", "taxable"),
    [(13_000, 0, 87_000), (19_000, 6_000, 81_000)],
)
def test_nc_state_election_independent_value(year, prepared, salt, taxable):
    """NC's itemized amount can beat its standard under either federal outcome."""
    # Independent derivation, Terra, 2026-11-30. D-401 p14 and Schedule A:
    # https://www.ncdor.gov/2024-d-401-individual-income-tax-instructions/open
    # https://www.ncdor.gov/2025-d-401-individual-income-tax-instructions/open
    result = _return(
        "NC",
        year,
        federal_itemized=FederalItemized(regular_tax=13_000, amt=13_000),
        state_and_local_taxes=salt,
        state_facts=state_facts.NC(itemized_deductions=prepared),
    )
    assert result.state_taxable_income == taxable


@pytest.mark.parametrize(
    ("year", "wages", "taxable"),
    [(2024, 134_650, 116_650), (2025, 137_500, 119_350)],
)
def test_me_phaseout_after_electing_the_prepared_amount(year, wages, taxable):
    """Maine applies its worksheet to the elected prepared amount."""
    # Independent derivation, Terra, 2026-11-30. Schedule 2 L7 = 26,000.
    # The worksheet's 0.5000 fraction leaves 13,000, before exemptions.
    # https://www.maine.gov/revenue/tax-return-forms/individual-income-tax-2024
    # https://www.maine.gov/revenue/tax-return-forms/individual-income-tax-2025
    result = evaluate_return(
        year=year,
        state="ME",
        filing_status="Single",
        w2_income=wages,
        backend="graph",
        allow_unvalidated=True,
        federal_itemized=FederalItemized(regular_tax=20_000, amt=20_000),
        state_and_local_taxes=6_000,
        state_facts=state_facts.ME(itemized_deductions=26_000),
    )
    assert result.state_taxable_income == taxable


@pytest.mark.parametrize("value", [-1, math.inf, math.nan, True, "1000"])
def test_prepared_amount_is_finite_nonnegative_and_strict(value):
    """Invalid public amounts fail before the election can ignore them."""
    for model in (
        state_facts.CA,
        state_facts.MD,
        state_facts.ME,
        state_facts.NC,
        state_facts.NY,
    ):
        with pytest.raises(ValidationError):
            model(itemized_deductions=value)


@pytest.mark.parametrize("state", ["CA", "NC", "MD", "ME", "NY"])
def test_conditional_requirement_is_discoverable(state):
    """The registry exposes conditional and unconditional presence separately."""
    (descriptor,) = [
        descriptor
        for descriptor in state_facts.available(state, 2025)
        if descriptor.name == "itemized_deductions"
    ]
    assert descriptor.required_by == ()
    (condition,) = descriptor.required_when
    assert condition.id == "state.itemized_deductions.federal_expenses"
    assert condition.engine == "graph"
    assert condition.unless_federal_standard == (state not in {"CA", "NC", "NY"})


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("backend", ["auto", "graph"])
def test_nc_separate_return_refuses_missing_spouse_election(year, backend):
    """Auto and explicit graph both refuse the unavailable NC filing context."""
    with pytest.raises(UnsupportedReturnError, match="spouse"):
        evaluate_return(
            year=year,
            state="NC",
            filing_status="Married/Sep",
            w2_income=100_000,
            backend=backend,
            allow_unvalidated=True,
        )


@pytest.mark.parametrize("on_error", ["raise", "ignore", "warn"])
def test_repeated_cross_groups_preserve_expanded_row_indices(on_error):
    """Repeated groups count toward the original expanded index."""
    with pytest.raises(UnsupportedInputError) as failure:
        evaluate_returns(
            year=2025,
            state=["NC", "NC", "MD"],
            w2_income=100_000,
            state_and_local_taxes=[0, 1000],
            state_facts=state_facts.NC(itemized_deductions=0),
            backend="graph",
            allow_unvalidated=True,
            mode="cross",
            on_error=on_error,
        )
    assert failure.value.identifier == "state_facts.MD.itemized_deductions"
    assert failure.value.details["row_index"] == 5


def test_interleaved_zip_groups_report_earliest_expanded_row():
    """Group evaluation order cannot mask an earlier required fact."""
    with pytest.raises(UnsupportedInputError) as failure:
        evaluate_returns(
            year=2025,
            state=["NC", "MD", "NC"],
            w2_income=100_000,
            state_and_local_taxes=[0, 1000, 1000],
            backend="graph",
            allow_unvalidated=True,
            mode="zip",
        )
    assert failure.value.identifier == "state_facts.MD.itemized_deductions"
    assert failure.value.details["row_index"] == 1


@pytest.mark.parametrize(
    ("status", "wages", "prepared", "deduction"),
    [
        ("single", 250_000, 10_000, 6_250),
        ("single", 250_000, 6_000, 3_350),
        ("married_joint", 400_000, 50_000, 35_000),
        ("married_joint", 400_000, 20_000, 6_700),
    ],
)
def test_md_2025_published_deduction_examples(status, wages, prepared, deduction):
    """The prepared amount is reduced before Maryland's election."""
    # Published worked examples 1 and 2, pp4-5, Maryland Comptroller tax alert.
    # https://www.marylandcomptroller.gov/content/dam/mdcomp/tax/legal-publications/alerts/tax-alert-changes-to-standard-and-itemized-deductions-and-to-state-and-local-income-tax-rates-from-the-2025-legislative-session.pdf
    from tenforty.backends.graph import _load_resolved_graph
    from tenforty.graphlib import FilingStatus, Runtime

    runtime = Runtime(_load_resolved_graph(2025), FilingStatus.from_str(status))
    runtime.set("us_1040_L1a_wages", wages)
    runtime.set("us_1040_DeductionChoice", 1)
    runtime.set("md_502_L17_itemized", prepared)
    assert runtime.eval("md_502_L17_deduction") == deduction


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", ["CA", "NC", "MD", "ME", "NY"])
def test_legacy_expense_also_requires_state_amount(state, year):
    """The legacy scalar still signals expenses independently of its warning."""
    with (
        pytest.warns(LegacyItemizedDeductionsWarning),
        pytest.raises(UnsupportedInputError, match="itemized_deductions"),
    ):
        _return(state, year, itemized_deductions=1000)
    with pytest.warns(LegacyItemizedDeductionsWarning):
        _return(
            state,
            year,
            itemized_deductions=1000,
            state_facts=getattr(state_facts, state)(itemized_deductions=0),
        )


@pytest.mark.parametrize(("year", "taxable"), [(2024, 70_400), (2025, 69_850)])
def test_me_ignores_a_hypothetical_prepared_amount_on_federal_standard(year, taxable):
    """Federal standard bars state itemization even with a large supplied amount."""
    # Terra, independent derivation, 2026-11-30. The 26,000 is an unused
    # counterfactual, not an allowable filed Schedule 2 line 7.
    # https://mainelegislature.org/legis/statutes/36/title36sec5125.html
    result = evaluate_return(
        year=year,
        state="ME",
        filing_status="Single",
        w2_income=90_000,
        backend="graph",
        standard_or_itemized="Standard",
        state_facts=state_facts.ME(itemized_deductions=26_000),
    )
    assert result.state_taxable_income == taxable


@pytest.mark.parametrize(
    ("year", "state", "gain", "taxable", "tax"),
    [
        (2024, "MD", 24_650, 131_150, 6_270.375),
        (2025, "MD", 27_500, 133_350, 6_385.875),
        (2024, "ME", 24_650, 122_350, 8_255),
        (2025, "ME", 27_500, 124_850, 8_418),
    ],
)
def test_mixed_wages_and_ordinary_long_term_gain(year, state, gain, taxable, tax):
    """Assert source-derived state taxable income and tax with mixed income."""
    # Independent derivation, Terra, 2026-11-30:
    # docs/validation/derivations/md-me-mixed-gain-2024-2025.md
    result = evaluate_return(
        year=year,
        state=state,
        filing_status="Single",
        w2_income=110_000,
        long_term_capital_gains=gain,
        standard_or_itemized="Standard",
        backend="graph",
        allow_unvalidated=state == "MD",
    )
    assert result.state_taxable_income == taxable
    if state == "MD":
        # Booklet PDF p9 allows nearest-cent return entries; either half-cent
        # tie choice is within half a cent of the independently computed amount.
        assert result.state_total_tax == pytest.approx(tax, abs=0.005, rel=0)
    else:
        assert result.state_total_tax == tax


@pytest.mark.parametrize("state", ["MD", "ME"])
def test_corrupted_public_amount_fails_even_when_standard_is_forced(state):
    """The graph checks a supplied prepared value even on an unused branch."""
    valid = getattr(state_facts, state)(itemized_deductions=0)
    corrupted = valid.model_copy(update={"itemized_deductions": -1})
    with pytest.raises(UnsupportedInputError) as failure:
        _return(state, 2025, standard_or_itemized="Standard", state_facts=corrupted)
    assert failure.value.code == "fact_value_domain"
    assert failure.value.identifier == f"state_facts.{state}.itemized_deductions"


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("status", "joint_schedule", "exemptions"),
    [
        ("Single", False, 800),
        ("Married/Sep", False, 800),
        ("Married/Joint", True, 6400),
        ("Head_of_House", True, 6400),
        ("Widow(er)", True, 6400),
    ],
)
def test_md_ordinary_gain_by_filing_status(year, status, joint_schedule, exemptions):
    """Assert MD income and state-only income tax for every status."""
    # Terra's independent calculation, before credits and local tax:
    # docs/validation/derivations/md-me-all-status-mixed-gain-2024-2025.md
    taxable, exact_tax = {
        (2024, False): (126_515, 6_027.0375),
        (2024, True): (118_165, 5_560.3375),
        (2025, False): (125_865, 5_992.9125),
        (2025, True): (116_915, 5_500.9625),
    }[year, joint_schedule]
    result = evaluate_return(
        year=year,
        state="MD",
        filing_status=status,
        w2_income=100_000,
        long_term_capital_gains=30_015,
        dependent_exemptions=exemptions,
        standard_or_itemized="Standard",
        backend="graph",
        allow_unvalidated=True,
    )
    assert result.state_taxable_income == taxable
    assert result.state_total_tax == pytest.approx(exact_tax, abs=0.005, rel=0)


@pytest.mark.parametrize(
    ("year", "status", "taxable", "tax"),
    [
        (2024, "single", 116_813, 7_859),
        (2024, "married_separate", 116_813, 7_859),
        (2024, "married_joint", 90_815, 5_638),
        (2024, "head_of_household", 103_115, 6_633),
        (2024, "qualifying_widow", 95_815, 5_975),
        (2025, "single", 115_868, 7_776),
        (2025, "married_separate", 115_868, 7_776),
        (2025, "married_joint", 89_715, 5_549),
        (2025, "head_of_household", 102_365, 6_557),
        (2025, "qualifying_widow", 94_865, 5_893),
    ],
)
def test_me_ordinary_gain_by_filing_status(year, status, taxable, tax):
    """Access the precredit line so dependent credits are outside the assertion."""
    # Pin the published table below $100,000 and Terra's schedule calculation
    # at or above $100,000, as selected by the graph's filing policy:
    # docs/validation/derivations/md-me-all-status-mixed-gain-2024-2025.md
    # docs/validation/derivations/me-mixed-gain-table-2024-2025.md
    from tenforty.backends.graph import _load_resolved_graph
    from tenforty.graphlib import FilingStatus, Runtime

    runtime = Runtime(_load_resolved_graph(year), FilingStatus.from_str(status))
    runtime.set("us_1040_L1a_wages", 100_000)
    runtime.set("us_schedule_d_L8a_long_term_totals", 30_015)
    runtime.set("us_1040_DeductionChoice", -1)
    assert runtime.eval("me_1040me_L22_me_taxable_income") == taxable
    assert runtime.eval("me_1040me_L24_me_bracket_tax") == tax


@pytest.mark.parametrize(
    ("year", "status", "dependents", "taxable", "tax"),
    [
        (2024, "Married/Joint", 0, 104_515, 4_703),
        (2024, "Widow(er)", 1, 104_515, 4_703),
        (2024, "Head_of_House", 1, 110_890, 4_990),
        (2025, "Married/Joint", 0, 104_515, 4_442),
        (2025, "Widow(er)", 1, 104_515, 4_442),
        (2025, "Head_of_House", 1, 110_890, 4_713),
    ],
)
def test_nc_ordinary_gain_by_filing_status(year, status, dependents, taxable, tax):
    """Exercise ordinary mixed income under the admitted dependent statuses."""
    # Independent derivation, Terra, 2026-11-30:
    # docs/validation/derivations/nc-mixed-gain-status-2024-2025.md
    result = evaluate_return(
        year=year,
        state="NC",
        filing_status=status,
        w2_income=100_000,
        long_term_capital_gains=30_015,
        num_dependents=dependents,
        num_ctc_dependents=0,
        standard_or_itemized="Standard",
        backend="auto",
    )
    assert result.state_taxable_income == taxable
    assert result.state_total_tax == tax


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("value", [-1, 1.5])
def test_nc_raw_child_count_rejects_non_counts(year, value):
    """The declared count admits nonnegative integers and preserves them on a refusal."""
    from tenforty.graphlib import FilingStatus, ResolvedRuntime

    node = "nc_d400_QualifyingChildren"
    runtime = ResolvedRuntime(year, FilingStatus.married_joint())
    runtime.set(node, 1)
    with pytest.raises(UnsupportedInputError, match="nonnegative integer") as failure:
        runtime.set(node, value)
    assert failure.value.code == "fact_value_domain"
    assert failure.value.identifier == node
    assert runtime.eval(node) == 1


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("election", ["Auto", "Standard", "Itemized"])
def test_maine_discloses_federal_only_auto_election(year, election):
    """Only automatic elections report the federal-only choice."""
    result = _return(
        "ME",
        year,
        standard_or_itemized=election,
        federal_itemized=FederalItemized(regular_tax=20_000, amt=20_000),
        state_facts=state_facts.ME(itemized_deductions=18_000),
    )
    ids = {record.id for record in result.assumptions}
    assert ("me.itemized_deductions.federal_optimum" in ids) == (election == "Auto")


@pytest.mark.parametrize("year", [2024, 2025])
def test_maine_auto_election_is_silent_without_itemized_amounts(year):
    """With nothing itemized, Auto takes the standard deduction on both returns."""
    result = _return("ME", year, standard_or_itemized="Auto")
    ids = {record.id for record in result.assumptions}
    assert "me.itemized_deductions.federal_optimum" not in ids


def test_maryland_local_tax_keeps_2024_outside_validated_scope():
    """State-only evidence cannot admit a total missing local income tax."""
    from tenforty.graph_scope import IN_SCOPE
    from tenforty.models import OTSState

    assert (OTSState.MD, 2024) not in IN_SCOPE
    with pytest.raises(UnsupportedReturnError):
        evaluate_return(year=2024, state="MD", w2_income=100_000, backend="auto")


@pytest.mark.parametrize("mode", ["zip", "cross"])
def test_maine_auto_disclosure_survives_batch_evaluation(mode):
    """Each batch row carries the convention its election applies."""
    import json

    frame = evaluate_returns(
        year=2024,
        state="ME",
        w2_income=100_000,
        standard_or_itemized=["Auto", "Standard"],
        federal_itemized=FederalItemized(regular_tax=20_000, amt=20_000),
        state_facts=state_facts.ME(itemized_deductions=18_000),
        backend="graph",
        mode=mode,
    )
    ids = [{json.loads(record)["id"] for record in row} for row in frame["assumptions"]]
    assert "me.itemized_deductions.federal_optimum" in ids[0]
    assert "me.itemized_deductions.federal_optimum" not in ids[1]

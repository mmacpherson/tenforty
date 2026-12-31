"""OTS state inputs tenforty's maps do not deliver are refused, not dropped.

Each entry of ``tenforty.ots_state_gaps.OTS_STATE_INPUT_GAPS`` is a nonzero
input the state form uses that tenforty's OTS map never passes to the state
program. These tests check the refusal on every route into OTS, that zero and
unaffected inputs still compute, and, with the refusal lifted, that each entry
still drops its input: when a map is fixed, its witness fails here until the
entry is removed. The witnesses are structural (an input changed or not); no
expected tax value comes from tenforty.
"""

import warnings
from dataclasses import replace

import pytest

from tenforty import (
    BackendUnavailableError,
    FederalItemized,
    UnsupportedInputError,
    UnsupportedReturnError,
    core,
    ots_state_gaps,
)
from tenforty.graph_scope import graph_state_in_scope
from tenforty.models import STATE_TO_FORM, OTSState
from tenforty.ots_state_gaps import ITEMIZING_INPUTS, OTS_STATE_INPUT_GAPS
from tests.fixtures import ots_reference
from tests.fixtures.required_facts import credit_neutral_facts

pytestmark = [
    pytest.mark.requires_ots,
    pytest.mark.filterwarnings("ignore::DeprecationWarning"),
]

FORM_STATE = {form: state for state, form in STATE_TO_FORM.items() if form}

SINGLE = {"filing_status": "Single", "w2_income": 60_000.0}
JOINT = {"filing_status": "Married/Joint", "w2_income": 100_000.0}

NONZERO = {
    "taxable_interest": 5_000.0,
    "ordinary_dividends": 5_000.0,
    "short_term_capital_gains": 10_000.0,
    "long_term_capital_gains": 10_000.0,
    "self_employment_income": 20_000.0,
    "rental_income": 10_000.0,
    "num_dependents": 2,
    "filer_65_or_older": True,
    "spouse_65_or_older": True,
    "federal_itemized": FederalItemized(regular_tax=40_000.0, amt=40_000.0),
    "itemized_deductions": 40_000.0,
    "state_and_local_taxes": 30_000.0,
    "qualified_tips": 5_000.0,
    "qualified_overtime": 5_000.0,
    "vehicle_loan_interest": 5_000.0,
}
ZERO = {
    "num_dependents": 0,
    "filer_65_or_older": False,
    "spouse_65_or_older": False,
    "federal_itemized": FederalItemized(regular_tax=0.0, amt=0.0),
}

# Form 760 line 18 (no line 23 credit applies) for the VA gap inputs on the
# graph, worked by hand from the 2024 and 2025 Form 760 instructions (pp. 8-13
# and the p. 35 rate schedule). Independent derivation; review-va, 2026-12-16.
# filer_65_or_older, Single $60,000: age deduction 12,000 - (60,000 - 50,000)
#   = 2,000; L9 58,000; L12 930 + 800; L15 47,770 (2024) / 47,520 (2025);
#   tax 720 + 5.75% of the excess over 17,000 = 2,489.275 / 2,474.90.
# spouse_65_or_older, joint $100,000, spouse VAGI 0: joint AFAGI exceeds 75,000
#   by 25,000, so no age deduction; L12 1,860 + 800; L15 80,340 / 79,840;
#   tax 4,362.05 / 4,333.30; no Spouse Tax Adjustment (spouse VAGI 0).
# num_dependents=2, Single $60,000: L12 3 x 930; L15 48,710 / 48,460;
#   tax 2,543.325 / 2,528.95.
VA_GRAPH_GAP_TAX = {
    ("filer_65_or_older", 2024): 2_489,
    ("filer_65_or_older", 2025): 2_475,
    ("spouse_65_or_older", 2024): 4_362,
    ("spouse_65_or_older", 2025): 4_333,
    ("num_dependents", 2024): 2_543,
    ("num_dependents", 2025): 2_529,
}

# D-400 line 15 for the NC num_dependents gap on the graph, worked by hand from
# the 2024 and 2025 D-401 instructions (p. 13 Child Deduction Table, p. 14
# standard deduction chart and line 15 rate). Independent derivation;
# tenforty-s48h.95, 2026-12-18. Single, wages 60,000, two children for whom a
# federal child tax credit was allowed: federal AGI 60,000 is in the "Over
# $50,000 - Up to $60,000" row, $1,000 each, line 10b 2,000; line 11 12,750;
# line 14 45,250; tax 4.5% = 2,036.25 (2024) / 4.25% = 1,923.125 (2025).
NC_GRAPH_GAP_TAX = {
    ("num_dependents", 2024): 2_036,
    ("num_dependents", 2025): 1_923,
}

# Independent derivation from the 2024 and 2025 Form 1 instructions (same
# rules both years): Single, wages 60,000: line 11 2,000 (the cap), line 17
# 58,000, line 18 4,400, line 19 53,600, line 22 5% = 2,680 (over $24,000, no
# table). A short-term gain of 10,000 adds line 23a 8.5% = 850; a long-term
# gain of 10,000 adds line 24 5% = 500. Filer 65: line 18 5,100, line 19
# 52,900, tax 2,645. Joint, wages 100,000, spouse 65: line 11 2,000 (one
# earner), line 18 8,800 + 700 = 9,500, line 19 88,500, tax 4,425. None is
# eligible for No Tax Status or the Limited Income Credit, or reaches the
# surtax.
MA_GRAPH_TOTAL_TAX = {
    "short_term_capital_gains": 3_530,
    "long_term_capital_gains": 3_180,
    "filer_65_or_older": 2_645,
    "spouse_65_or_older": 4_425,
}

GAP_CASES = [
    pytest.param(gap, year, id=f"{gap.form_id}-{year}-{gap.name}")
    for gap in OTS_STATE_INPUT_GAPS
    for year in sorted(gap.years)
]


def _refused_for_schedule_se_first(gap, year) -> bool:
    """Whether the nt4h refusal (SE income, OTS 2018-2023) precedes this gap."""
    name_years = core._OTS_REFUSED_INCOMPLETE_YEARS.get(gap.name)
    return name_years is not None and year in name_years[0]


def _base(gap) -> dict:
    if gap.form_id == "OR_40":
        # Federal tax stays above the $8,500 OR-40 line 10 cap with or without
        # the Schedule 1-A deduction, so only the dropped subtraction can move
        # the Oregon result.
        return SINGLE | {"w2_income": 100_000.0}
    return JOINT if gap.name == "spouse_65_or_older" else SINGLE


def _with(gap, value) -> dict:
    return _base(gap) | {gap.name: value}


def _state(gap) -> str:
    return FORM_STATE[gap.form_id].value


def test_every_gap_names_a_bead_and_a_form_line():
    """Each refusal says where the input belongs and where its fix is tracked."""
    assert OTS_STATE_INPUT_GAPS
    for gap in OTS_STATE_INPUT_GAPS:
        assert gap.bead.startswith("tenforty-"), gap
        assert "line" in gap.form_line, gap
        assert gap.name in NONZERO, gap


@pytest.mark.parametrize("state", ["MA"])
def test_qualified_dividends_alone_are_refused_as_ordinary_dividends(state):
    """Qualified dividends lift ordinary_dividends, which MA 2023 still refuses.

    MA 2024 and 2025 map interest and dividends (tenforty-r91.14); 2023 does not.
    """
    with pytest.raises(UnsupportedInputError, match="ordinary_dividends="):
        ots_reference.evaluate_return(
            year=2023, state=state, qualified_dividends=5_000.0, **SINGLE
        )


def test_gaps_are_unique():
    """No (form, input) is listed twice for one year."""
    seen = set()
    for gap in OTS_STATE_INPUT_GAPS:
        for year in gap.years:
            key = (gap.form_id, year, gap.name)
            assert key not in seen, key
            seen.add(key)


def _assert_default_is_auto(year, state, inputs):
    """Assert an omitted backend gives auto's result, or its refusal, verbatim."""
    try:
        auto = ots_reference.evaluate_return(
            year=year, state=state, backend="auto", **inputs
        )
    except (
        BackendUnavailableError,
        UnsupportedInputError,
        UnsupportedReturnError,
    ) as auto_refusal:
        with pytest.raises(type(auto_refusal)) as default_refusal:
            ots_reference.evaluate_return(year=year, state=state, **inputs)
        assert str(default_refusal.value) == str(auto_refusal)
        return
    assert ots_reference.evaluate_return(year=year, state=state, **inputs) == auto


REFUSAL_CASES = [
    pytest.param(*case.values, backend, id=f"{case.id}-{backend}")
    for case in GAP_CASES
    for backend in ("ots", "auto", None)
    if not (backend == "auto" and case.values[0].form_id == "AZ_140")
]


@pytest.mark.parametrize(("gap", "year", "backend"), REFUSAL_CASES)
def test_a_nonzero_gap_input_is_refused(gap, year, backend):
    """Each route refuses unsupported inputs with its own capability reason.

    Auto sends a state and year in graph scope to graph, which computes the
    input instead (MA 2024-2025, tenforty-b72.40). An omitted backend is
    "auto": it computes, or refuses, exactly as auto does.
    """
    if backend is None:
        _assert_default_is_auto(year, _state(gap), _with(gap, NONZERO[gap.name]))
        return
    choice = {"backend": backend}
    graph_auto = backend == "auto" and year in (2024, 2025)
    if graph_auto and gap.form_id == "VA_760" and gap.name not in ITEMIZING_INPUTS:
        # VA 2024-2025 auto routes to the graph, which computes the age boxes
        # and dependents (tests/va_760_test.py) instead of refusing them.
        inputs = _with(gap, NONZERO[gap.name])
        result = ots_reference.evaluate_return(
            year=year,
            state=_state(gap),
            state_facts=credit_neutral_facts(_state(gap), inputs["filing_status"]),
            **inputs,
            **choice,
        )
        assert result.state_total_tax == VA_GRAPH_GAP_TAX[gap.name, year]
        return
    if graph_auto and gap.form_id == "NC_D400" and gap.name not in ITEMIZING_INPUTS:
        # NC 2024-2025 auto routes to the graph, which computes the line 10b
        # child deduction instead of refusing num_dependents.
        result = ots_reference.evaluate_return(
            year=year, state=_state(gap), **_with(gap, NONZERO[gap.name]), **choice
        )
        assert result.state_total_tax == NC_GRAPH_GAP_TAX[gap.name, year]
        return
    if (
        backend == "auto"
        and gap.form_id == "MA_1"
        and graph_state_in_scope(OTSState.MA, year)
    ):
        result = ots_reference.evaluate_return(
            year=year, state=_state(gap), **_with(gap, NONZERO[gap.name]), **choice
        )
        assert result.state_total_tax == MA_GRAPH_TOTAL_TAX[gap.name]
        return
    if graph_auto and gap.form_id == "OR_40":
        # Oregon 2025 auto routes to the graph, which subtracts the federal
        # Schedule 1-A deduction (Schedule OR-ASC codes 390-392; values in
        # tests/or_no_surprises_test.py). Federal tax stays above the $8,500
        # line 10 cap, so Oregon taxable income falls by the deduction.
        without = ots_reference.evaluate_return(
            year=year, state=_state(gap), **_base(gap), **choice
        )
        result = ots_reference.evaluate_return(
            year=year, state=_state(gap), **_with(gap, NONZERO[gap.name]), **choice
        )
        assert result.state_taxable_income == without.state_taxable_income - 5_000
        return
    with pytest.raises(UnsupportedInputError) as refusal:
        ots_reference.evaluate_return(
            year=year, state=_state(gap), **_with(gap, NONZERO[gap.name]), **choice
        )
    if graph_auto and gap.form_id in ("NC_D400", "VA_760"):
        state = _state(gap)
        assert refusal.value.identifier == f"state_facts.{state}.itemized_deductions"
        assert refusal.value.details["input"] == gap.name
        return
    message = str(refusal.value)
    if _refused_for_schedule_se_first(gap, year):
        assert "tenforty-" not in message
        assert f"{gap.name}=" in message
        return
    assert f"{gap.name}=" in message
    assert f"for {_state(gap)} on OTS ({gap.form_id} {year})" in message
    assert gap.bead not in message
    assert gap.form_line in message


# Arizona is in graph scope, so auto computes what OTS refuses. Form 140 2024
# and 2025: line 43 14,600/15,750 (29,200/31,500 joint), line 38 2,100 per
# filer 65 or older, line 46 2.5% in whole dollars, line 49 $100 per child. The
# age cases are past the federal senior deduction's phase-out.
AZ_AUTO_CASES = [
    (2024, {**SINGLE, "num_dependents": 2}, 935),
    (2025, {**SINGLE, "num_dependents": 2}, 906),
    (2024, {**SINGLE, "w2_income": 200_000.0, "filer_65_or_older": True}, 4_583),
    (2025, {**SINGLE, "w2_income": 200_000.0, "filer_65_or_older": True}, 4_554),
    (2024, {**JOINT, "w2_income": 300_000.0, "spouse_65_or_older": True}, 6_718),
    (2025, {**JOINT, "w2_income": 300_000.0, "spouse_65_or_older": True}, 6_660),
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(("year", "inputs", "tax"), AZ_AUTO_CASES)
def test_auto_computes_arizona_inputs_ots_refuses(year, inputs, tax):
    """Auto sends Arizona to graph, which applies the dependent and age lines."""
    result = ots_reference.evaluate_return(
        year=year, state="AZ", backend="auto", **inputs
    )
    assert result.state_total_tax == tax


@pytest.mark.parametrize(("gap", "year"), GAP_CASES)
def test_zero_passes(gap, year):
    """A zero value is not a dropped input, so the return computes."""
    result = ots_reference.evaluate_return(
        year=year,
        state=_state(gap),
        backend="ots",
        **_with(gap, ZERO.get(gap.name, 0.0)),
    )
    assert result.state_total_tax >= 0


@pytest.mark.parametrize(
    ("state", "year", "unaffected"),
    [
        ("MA", 2025, {"num_dependents": 2}),
        ("NJ", 2025, {"taxable_interest": 5_000.0}),
        ("PA", 2025, {"ordinary_dividends": 5_000.0}),
        ("VA", 2025, {"long_term_capital_gains": 10_000.0}),
        ("NC", 2025, {"self_employment_income": 20_000.0}),
        ("AZ", 2025, {"taxable_interest": 5_000.0}),
    ],
)
def test_an_unaffected_input_still_computes_and_moves_the_state(
    state, year, unaffected
):
    """Inputs the map does carry are not refused, and still reach the state."""
    base = ots_reference.evaluate_return(
        year=year, state=state, backend="ots", **SINGLE
    )
    changed = ots_reference.evaluate_return(
        year=year, state=state, backend="ots", **SINGLE, **unaffected
    )
    assert changed.state_total_tax != base.state_total_tax


@pytest.mark.parametrize("form_id", ["VA_760", "NC_D400"])
@pytest.mark.parametrize("name", ITEMIZING_INPUTS)
@pytest.mark.requires_ots_reference
def test_itemizing_inputs_pass_when_the_standard_deduction_is_forced(form_id, name):
    """With standard_or_itemized='Standard', the state's standard deduction holds."""
    state = FORM_STATE[form_id].value
    extra = {name: NONZERO[name]}
    if name == "state_and_local_taxes":
        extra["federal_itemized"] = FederalItemized(regular_tax=0.0, amt=0.0)
    result = ots_reference.evaluate_return(
        year=2025,
        state=state,
        standard_or_itemized="Standard",
        backend="ots",
        **SINGLE,
        **extra,
    )
    assert result.state_total_tax > 0


@pytest.mark.parametrize("form_id", ["VA_760", "NC_D400"])
def test_itemizing_refusal_names_the_standard_remedy(form_id):
    """The refusal tells a standard-deduction filer how to proceed."""
    state = FORM_STATE[form_id].value
    with pytest.raises(UnsupportedInputError, match="standard_or_itemized='Standard'"):
        ots_reference.evaluate_return(
            year=2025, state=state, itemized_deductions=1, backend="ots", **SINGLE
        )


@pytest.mark.parametrize("mode", ["cross", "zip"])
@pytest.mark.parametrize("backend", ["ots", "auto"])
def test_one_refused_row_refuses_the_whole_batch(monkeypatch, mode, backend):
    """The batch preflight refuses before any row is evaluated.

    MA 2023 is OTS-only, so auto reaches the same OTS refusal.
    """
    from tenforty import core

    calls = []
    real = core.evaluate_natural_input_form

    def recording(*args, **kwargs):
        calls.append(args[:2])
        return real(*args, **kwargs)

    monkeypatch.setattr(core, "evaluate_natural_input_form", recording)
    with pytest.raises(UnsupportedInputError, match="long_term_capital_gains"):
        ots_reference.evaluate_returns(
            year=2023,
            state="MA",
            w2_income=[60_000.0, 70_000.0],
            long_term_capital_gains=[0.0, 10_000.0],
            mode=mode,
            backend=backend,
        )
    assert calls == []


@pytest.mark.parametrize(("gap", "year"), GAP_CASES)
def test_each_gap_still_drops_its_input(monkeypatch, gap, year):
    """Witness: with the refusal lifted, the input leaves the state result as is.

    When a map carries the input, this fails: remove the entry, and its bead's
    fix is done.
    """
    monkeypatch.setattr(ots_state_gaps, "OTS_STATE_INPUT_GAPS", ())
    monkeypatch.setattr(core, "_OTS_REFUSED_INCOMPLETE_YEARS", {})
    before_call = dict(_base(gap))
    after_call = _with(gap, NONZERO[gap.name])
    if gap.name == "state_and_local_taxes":
        itemizer = FederalItemized(regular_tax=20_000.0, amt=20_000.0)
        before_call["federal_itemized"] = after_call["federal_itemized"] = itemizer
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        before = ots_reference.evaluate_return(
            year=year, state=_state(gap), backend="ots", **before_call
        )
        after = ots_reference.evaluate_return(
            year=year, state=_state(gap), backend="ots", **after_call
        )
    for field in (
        "state_adjusted_gross_income",
        "state_taxable_income",
        "state_total_tax",
    ):
        assert getattr(after, field) == getattr(before, field), field


# --- Michigan: the whole OTS return is refused -------------------------------

MI_YEARS = sorted(year for (state, year) in ots_reference.REFERENCE_OTS.refused_returns)


def test_only_michigan_is_refused_whole():
    """Refusing a whole OTS return is a decision; adding one fails here."""
    assert set(ots_reference.REFERENCE_OTS.refused_returns) == {
        (OTSState.MI, 2024),
        (OTSState.MI, 2025),
    }


@pytest.mark.parametrize("year", MI_YEARS)
@pytest.mark.parametrize("backend", ["ots"])
@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
def test_ots_michigan_is_refused(year, backend, on_error):
    """OTS refuses MI under every on_error, naming the reason."""
    choice = {"backend": backend}
    with pytest.raises(UnsupportedReturnError) as refusal:
        ots_reference.evaluate_return(
            year=year, state="MI", **SINGLE, on_error=on_error, **choice
        )
    message = str(refusal.value)
    assert "OTS Michigan applies no personal exemption" in message
    assert "tenforty-" not in message
    assert "backend='graph'" in message


@pytest.mark.parametrize("year", MI_YEARS)
@pytest.mark.parametrize("backend", ["ots"])
def test_a_batch_with_a_michigan_row_is_refused_whole(year, backend):
    """One MI row refuses the batch before any row runs."""
    with pytest.raises(UnsupportedReturnError, match="OTS refuses the MI"):
        ots_reference.evaluate_returns(
            year=year,
            state=["CA", "MI"],
            w2_income=[60_000.0, 60_000.0],
            mode="zip",
            backend=backend,
        )


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", MI_YEARS)
@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
def test_the_default_computes_michigan_on_graph(year, on_error):
    """The default is auto, which computes MI on graph where OTS refuses it."""
    result = ots_reference.evaluate_return(
        year=year, state="MI", **SINGLE, on_error=on_error
    )
    assert result == ots_reference.evaluate_return(
        year=year, state="MI", **SINGLE, on_error=on_error, backend="graph"
    )
    assert result.state_total_tax > 0


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", MI_YEARS)
@pytest.mark.parametrize("backend", ["graph", "auto"])
def test_graph_computes_michigan_without_the_opt_in(year, backend):
    """Graph MI is in scope, so graph and auto compute it."""
    result = ots_reference.evaluate_return(
        year=year, state="MI", backend=backend, **SINGLE
    )
    assert result.state_total_tax > 0


@pytest.mark.parametrize("year", MI_YEARS)
def test_ots_michigan_still_applies_no_exemption(monkeypatch, year):
    """Witness: with the refusal lifted, filing status leaves OTS MI unchanged.

    MI-1040 line 9a gives an exemption per filer, spouse and dependent, so a
    joint return at the same income owes less than a single one. When the map
    passes exemptions, this fails: remove the MI entry.
    """
    monkeypatch.setattr(
        ots_reference,
        "REFERENCE_OTS",
        replace(ots_reference.REFERENCE_OTS, refused_returns={}),
    )
    single = ots_reference.evaluate_return(
        year=year, state="MI", w2_income=60_000.0, backend="ots"
    )
    joint = ots_reference.evaluate_return(
        year=year,
        state="MI",
        w2_income=60_000.0,
        filing_status="Married/Joint",
        num_dependents=2,
        backend="ots",
    )
    assert joint.state_taxable_income == single.state_taxable_income

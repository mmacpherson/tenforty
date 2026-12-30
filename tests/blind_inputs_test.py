"""filer_blind and spouse_blind: filing-status rules, defaults, shape, state records.

Structural checks only; no tax value here is an expectation of its own. The
federal values are pinned by tests/blind_filer_fixture_test.py against an
independent derivation. The per-box amounts used below are published table
rows: the additional standard deduction per box is the same for age and
blindness, $1,950 (Single, Head of household) or $1,550 (married, qualifying
surviving spouse) for 2024 and $2,000 or $1,600 for 2025 (Form 1040
instructions, "Standard Deduction Chart for People Who Were Born Before
January 2, 1960, or Were Blind", i1040gi 2024 and 2025; sources in
tests/fixtures/blind-filers/evidence.md).

The state record tests are structural: they check which assumption records
a return carries, never a state tax amount.
"""

from __future__ import annotations

import pytest
from hypothesis import example, given, settings
from hypothesis import strategies as st

import tenforty
from tenforty import routing, state_facts
from tenforty.backends.graph import GraphBackend
from tenforty.models import OTSState, TaxReturnInput
from tests.fixtures import ots_reference

STATUSES = ["Single", "Married/Joint", "Head_of_House", "Married/Sep", "Widow(er)"]
MARRIED = ("Married/Joint", "Married/Sep")
NOT_MARRIED = ("Single", "Head_of_House", "Widow(er)")

PER_BOX = {
    (2024, "Single"): 1_950.0,
    (2024, "Head_of_House"): 1_950.0,
    (2024, "Married/Joint"): 1_550.0,
    (2024, "Married/Sep"): 1_550.0,
    (2024, "Widow(er)"): 1_550.0,
    (2025, "Single"): 2_000.0,
    (2025, "Head_of_House"): 2_000.0,
    (2025, "Married/Joint"): 1_600.0,
    (2025, "Married/Sep"): 1_600.0,
    (2025, "Widow(er)"): 1_600.0,
}

BLINDNESS_IDS = frozenset(
    {provision.ident for provision in state_facts.BLINDNESS_PROVISIONS}
    | {state_facts.BLINDNESS_NOT_RESEARCHED_ID}
)

_DOLLARS = st.integers(0, 800_000).map(float)


def _graph(**kwargs):
    return tenforty.evaluate_return(backend="graph", allow_unvalidated=True, **kwargs)


def _required_facts(state: str | None, status: str, w2_income: float) -> dict:
    """Return the state facts a graph return of that state and status needs."""
    if state == "IN":
        return {"state_facts": state_facts.IN(county_code=49)}
    if state == "MO":
        return {"eitc_eligible": False}
    if state == "MS" and status == "Married/Joint":
        return {
            "state_facts": state_facts.MS(
                taxpayer_adjusted_gross_income=w2_income,
                spouse_adjusted_gross_income=0,
            )
        }
    if state == "VA" and status == "Married/Joint":
        return {"state_facts": state_facts.VA(spouse_virginia_adjusted_gross_income=0)}
    return {}


def _state_graph(state: str, filing_status: str, w2_income: float, **kwargs):
    if state == "IA" and kwargs.get("year") == 2025:
        kwargs["state_facts"] = state_facts.IA(
            county=77,
            district=1737,
            **({"partner_senior": False} if filing_status == "Married/Sep" else {}),
        )
    return _graph(
        state=state,
        filing_status=filing_status,
        w2_income=w2_income,
        **_required_facts(state, filing_status, w2_income),
        **kwargs,
    )


def _blindness_ids(result) -> list[str]:
    return sorted(a.id for a in result.assumptions if a.id in BLINDNESS_IDS)


# --- filing-status rules -----------------------------------------------------


@pytest.mark.requires_graph
@pytest.mark.parametrize("status", MARRIED)
def test_spouse_blind_is_accepted_on_married_statuses(status):
    """As spouse_65_or_older: a married return counts the spouse's box."""
    result = _graph(
        year=2025, filing_status=status, w2_income=60_000, spouse_blind=True
    )
    assert (
        result.federal_taxable_income
        < _graph(
            year=2025, filing_status=status, w2_income=60_000
        ).federal_taxable_income
    )


@pytest.mark.parametrize("status", NOT_MARRIED)
@pytest.mark.parametrize(
    "year",
    [
        pytest.param(2019, marks=pytest.mark.requires_ots),
        pytest.param(2023, marks=pytest.mark.requires_ots),
        2024,
        2025,
    ],
)
def test_spouse_blind_is_refused_without_a_spouse_box(status, year):
    """As spouse_65_or_older: a status with no spouse box raises, naming the input."""
    with pytest.raises(ValueError, match="spouse_blind"):
        tenforty.evaluate_return(
            year=year, filing_status=status, w2_income=60_000, spouse_blind=True
        )
    with pytest.raises(ValueError, match="spouse_blind"):
        tenforty.evaluate_returns(
            year=[year], filing_status=[status], w2_income=[60_000], spouse_blind=[True]
        )


@pytest.mark.requires_ots
@pytest.mark.parametrize("status", STATUSES)
def test_filer_blind_is_accepted_on_every_status(status):
    """Every status has a filer box, so filer_blind is accepted on each."""
    result = tenforty.evaluate_return(
        year=2023, filing_status=status, w2_income=60_000, filer_blind=True
    )
    assert result.federal_taxable_income >= 0


@pytest.mark.requires_graph
def test_spouse_box_on_a_separate_return_counts_federally_only_once():
    """MFS: one spouse box, the same amount as the filer's box (IRS no-income rule)."""
    common = dict(year=2025, filing_status="Married/Sep", w2_income=60_000)
    filer = _graph(**common, filer_blind=True).federal_taxable_income
    spouse = _graph(**common, spouse_blind=True).federal_taxable_income
    assert filer == spouse


@pytest.mark.requires_graph
@pytest.mark.parametrize("status", STATUSES)
def test_blindness_never_gives_the_senior_deduction(status):
    """Schedule 1-A Part V is age-only: a blind filer under 65 gets one box only."""
    married = status in MARRIED
    common = dict(year=2025, filing_status=status, w2_income=60_000)
    base = _graph(**common)
    blind = _graph(**common, filer_blind=True, spouse_blind=married)
    boxes = 2 if married else 1
    assert base.federal_taxable_income - blind.federal_taxable_income == pytest.approx(
        PER_BOX[(2025, status)] * boxes, abs=1e-6
    )


# --- defaults ----------------------------------------------------------------


def _fields(result) -> dict:
    return result.model_dump()


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", [None, "CA", "MA", "OR"])
def test_explicit_false_is_the_default_on_graph(year, state):
    """Structural: passing both flags False gives the same graph result as omitting them."""
    common = dict(
        year=year, state=state, filing_status="Married/Joint", w2_income=90_000
    )
    assert _fields(_graph(**common)) == _fields(
        _graph(**common, filer_blind=False, spouse_blind=False)
    )


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2018, 2021, 2023])
@pytest.mark.parametrize("state", [None, "CA", "NY"])
def test_explicit_false_is_the_default_on_ots(year, state):
    """Structural: passing both flags False gives the same OTS result as omitting them."""
    common = dict(
        year=year, state=state, filing_status="Married/Joint", w2_income=90_000
    )
    assert _fields(tenforty.evaluate_return(**common)) == _fields(
        tenforty.evaluate_return(**common, filer_blind=False, spouse_blind=False)
    )


@pytest.mark.requires_ots
def test_batch_frame_carries_the_flags_with_false_defaults():
    """The batch frame has the two input columns after the age flags, False by default."""
    frame = tenforty.evaluate_returns(
        year=[2023, 2023],
        filing_status=["Single", "Married/Joint"],
        w2_income=[1, 2],
        mode="zip",
    )
    columns = frame.columns
    assert columns.index("filer_blind") == columns.index("spouse_65_or_older") + 1
    assert columns.index("spouse_blind") == columns.index("filer_blind") + 1
    assert frame["filer_blind"].to_list() == [False, False]
    assert frame["spouse_blind"].to_list() == [False, False]


# --- OTS: the flag does not persist between returns --------------------------


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2018, 2020, 2023])
def test_ots_blind_return_does_not_leak_into_the_next(year):
    """An OTS blind return leaves no box set for the next return in the process."""
    common = dict(year=year, filing_status="Married/Joint", w2_income=80_000)
    before = _fields(tenforty.evaluate_return(**common))
    tenforty.evaluate_return(**common, filer_blind=True, spouse_blind=True)
    assert _fields(tenforty.evaluate_return(**common)) == before


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2024, 2025])
def test_ots_reference_blind_return_does_not_leak_into_the_next(year):
    """As above, for OTS 2024-2025 through the test-only reference entry."""
    common = dict(year=year, filing_status="Married/Joint", w2_income=80_000)
    before = _fields(ots_reference.evaluate_return(**common, backend="ots"))
    ots_reference.evaluate_return(
        **common, filer_blind=True, spouse_blind=True, backend="ots"
    )
    assert _fields(ots_reference.evaluate_return(**common, backend="ots")) == before


# --- planning entry points ---------------------------------------------------


@pytest.mark.requires_graph
def test_solve_for_income_round_trips_with_a_blind_filer():
    """solve_for_income reads the blind box: it recovers the wages of a blind filer's tax."""
    common = dict(
        year=2025, filing_status="Single", filer_blind=True, eitc_eligible=False
    )
    target = tenforty.evaluate_return(w2_income=60_000, **common).federal_total_tax
    income = tenforty.solve_for_income(target_tax=target, **common)
    replay = tenforty.evaluate_return(w2_income=income, **common)
    assert replay.federal_total_tax == pytest.approx(target, abs=0.5)


@pytest.mark.requires_graph
def test_solve_for_income_refuses_a_spouse_box_without_a_spouse():
    """solve_for_income applies the spouse-box rule of evaluate_return."""
    with pytest.raises(ValueError, match="spouse_blind"):
        tenforty.solve_for_income(
            target_tax=5_000, year=2025, filing_status="Single", spouse_blind=True
        )


@pytest.mark.requires_graph
def test_marginal_rate_reads_the_blind_box():
    """The blind box moves taxable income across a bracket edge, so the rate drops.

    2025 Single, wages 65,000: taxable income is 49,250 without the box and
    47,250 with it, on either side of the 48,475 edge between the 12% and 22%
    brackets (Rev. Proc. 2024-40, Table 3, p.6,
    https://www.irs.gov/pub/irs-drop/rp-24-40.pdf). Only a flag that reaches
    the computation can change the rate.
    """
    common = dict(year=2025, filing_status="Single", w2_income=65_000)
    sighted = tenforty.marginal_rate(**common)
    blind = tenforty.marginal_rate(**common, filer_blind=True)
    assert blind < sighted
    sighted_all = tenforty.marginal_rates(**common)
    blind_all = tenforty.marginal_rates(**common, filer_blind=True)
    assert blind_all["w2_income"] < sighted_all["w2_income"]


# --- properties (inherit the profile's example count) ------------------------


@settings(deadline=None)
@given(
    year=st.sampled_from([2024, 2025]),
    filing_status=st.sampled_from(STATUSES),
    w2_income=_DOLLARS,
    interest=st.one_of(st.just(0.0), _DOLLARS),
    long_term=st.one_of(st.just(0.0), _DOLLARS),
    iso=st.one_of(st.just(0.0), _DOLLARS),
    itemized=st.one_of(st.just(0.0), st.integers(0, 80_000).map(float)),
    election=st.sampled_from(["Auto", "Standard", "Itemized"]),
    age=st.booleans(),
    spouse_age=st.booleans(),
    spouse=st.booleans(),
)
@example(
    year=2024,
    filing_status="Married/Joint",
    w2_income=0.0,
    interest=0.0,
    long_term=0.0,
    iso=133_301.0,
    itemized=30_751.0,
    election="Auto",
    age=False,
    spouse_age=True,
    spouse=False,
)
@pytest.mark.requires_graph
def test_a_blind_box_never_raises_taxable_income_or_forced_election_tax(
    year,
    filing_status,
    w2_income,
    interest,
    long_term,
    iso,
    itemized,
    election,
    age,
    spouse_age,
    spouse,
):
    """A blind box raises line 12 only: AGI holds and taxable income never rises.

    Total tax never rises under a forced election. Under "Auto" it can (see
    test_auto_switches_election_when_a_blind_box_makes_the_standard_larger),
    so the tax assertion is scoped to forced elections.
    """
    married = filing_status in MARRIED
    common = dict(
        year=year,
        filing_status=filing_status,
        w2_income=w2_income,
        taxable_interest=interest,
        long_term_capital_gains=long_term,
        incentive_stock_option_gains=iso,
        itemized_deductions=itemized,
        standard_or_itemized=election,
        filer_65_or_older=age,
        spouse_65_or_older=spouse_age and married,
        # A separate filer 65 or older can have a Schedule R credit, which
        # depends on whether they lived apart from the spouse.
        lived_with_spouse=False if filing_status == "Married/Sep" else None,
    )
    sighted = _graph(**common)
    blind = _graph(**common, filer_blind=not spouse, spouse_blind=spouse and married)
    assert blind.federal_adjusted_gross_income == sighted.federal_adjusted_gross_income
    assert blind.federal_taxable_income <= sighted.federal_taxable_income + 1e-6
    if election != "Auto":
        assert blind.federal_total_tax <= sighted.federal_total_tax + 1e-6


@settings(deadline=None)
@given(
    year=st.sampled_from([2024, 2025]),
    filing_status=st.sampled_from(STATUSES),
    w2_income=_DOLLARS,
    age=st.booleans(),
    spouse_age=st.booleans(),
    filer_blind=st.booleans(),
    spouse=st.booleans(),
)
@pytest.mark.requires_graph
def test_one_more_box_lowers_taxable_income_by_the_per_box_amount(
    year, filing_status, w2_income, age, spouse_age, filer_blind, spouse
):
    """Wages only, standard deduction: line 15 falls by exactly one box when positive."""
    married = filing_status in MARRIED
    common = dict(
        year=year,
        filing_status=filing_status,
        w2_income=w2_income,
        standard_or_itemized="Standard",
        filer_65_or_older=age,
        spouse_65_or_older=spouse_age and married,
    )
    if spouse and married:
        fewer = _graph(**common, filer_blind=filer_blind)
        more = _graph(**common, filer_blind=filer_blind, spouse_blind=True)
    else:
        fewer = _graph(**common, filer_blind=False)
        more = _graph(**common, filer_blind=True)
    if more.federal_taxable_income > 0:
        assert fewer.federal_taxable_income - more.federal_taxable_income == (
            pytest.approx(PER_BOX[(year, filing_status)], abs=1e-6)
        )
    else:
        assert more.federal_taxable_income == 0


# --- state records (structural) ----------------------------------------------


_GRAPH_RECORDS = {
    "AR": ["ar.ar1000f.line_7a.blind_personal_credit_not_applied"],
    "AZ": ["az.form_140.line_39.blind_exemption_not_applied"],
    "CA": ["ca.form_540.line_8.blind_exemption_credit_not_applied"],
    "DC": ["dc.d40.line_18.blind_standard_deduction_not_applied"],
    "DE": ["de.pit_res.line_21.blind_standard_deduction_not_applied"],
    "HI": ["hi.n11.line_25.disability_exemption_not_applied"],
    "IA": ["ia.ia_1040.line_8.blind_exemption_credit_not_applied"],
    "ID": ["id.form_40.line_16.blind_standard_deduction_not_applied"],
    "IL": ["il.il_1040.line_10c.blind_exemption_not_applied"],
    "IN": ["in.it40.schedule_3_line_4.blind_exemption_not_applied"],
    "KS": ["ks.k40.line_4.blind_standard_deduction_not_applied"],
    "KY": ["ky.form_740.blind_personal_tax_credit_not_applied"],
    "MA": ["ma.form_1.line_2d.blindness_exemption_not_applied"],
    "MD": ["md.form_502.line_19.blind_exemption_not_applied"],
    "ME": [],
    "MI": ["mi.mi_1040.line_9b.special_exemption_not_applied"],
    "MN": ["mn.form_m1.line_4.blind_standard_deduction_not_applied"],
    "MO": ["mo.mo_1040.line_14.blind_standard_deduction_not_applied"],
    "MS": ["ms.form_80_105.line_8.blind_exemption_not_applied"],
    "ND": ["nd.nd_1.line_1b.federal_blind_deduction_not_applied"],
    "NE": ["ne.form_1040n.line_6.blind_standard_deduction_not_applied"],
    "NJ": ["nj.nj_1040.line_8.blind_exemption_not_applied"],
    "NM": ["nm.pit_adj.line_13.blind_exemption_not_applied"],
    "OK": ["ok.form_511.line_11.blind_exemption_not_applied"],
    "OR": [
        "or.or_40.line_17.blind_standard_deduction_not_applied",
        "or.or_40.line_6.severe_disability_exemption_not_applied",
    ],
    "VA": ["va.form_760.line_12.blind_exemption_not_applied"],
    "VT": ["vt.in111.line_4.blind_standard_deduction_not_applied"],
    "WI": ["wi.form_1.line_15.blind_worker_transportation_credit_not_computed"],
    "CO": [],
    "MT": [],
    "SC": [],
    "UT": [],
    "AL": [],
    "CT": [],
    "GA": [],
    "NC": [],
    "NY": [],
    "OH": [],
    "PA": [],
    "RI": [],
    "WV": [],
    "TX": [],
    "FL": [],
}

_GRAPH_RECORDS_BY_YEAR = {
    ("IA", 2025): [],
    ("LA", 2024): ["la.it540.line_6.blind_exemption_not_applied"],
    ("LA", 2025): [],
    ("NH", 2024): ["nh.dp10.line_8.blind_exemption_not_applied"],
    ("NH", 2025): [],
}


def _graph_records(state: str, year: int) -> list[str]:
    return _GRAPH_RECORDS_BY_YEAR.get((state, year), _GRAPH_RECORDS.get(state, []))


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", sorted({*_GRAPH_RECORDS, "LA", "NH"}))
def test_graph_state_records_for_a_blind_filer(year, state):
    """Structural: which blindness records a blind filer's state return carries."""
    common = dict(year=year, state=state, filing_status="Single", w2_income=60_000)
    blind = _state_graph(**common, filer_blind=True)
    assert _blindness_ids(blind) == _graph_records(state, year)
    assert _blindness_ids(_state_graph(**common)) == []


_JOINT_ONLY = ("IA", "ID", "IL", "IN", "MA", "NJ", "WI")


@pytest.mark.requires_graph
@pytest.mark.parametrize("state", (*_JOINT_ONLY, "DC", "MS", "NE", "OK", "VA"))
def test_graph_spouse_box_on_a_separate_return(state):
    """Structural: joint-only states record a spouse's box on a joint return only."""
    common = dict(year=2025, state=state, w2_income=60_000, spouse_blind=True)
    joint = _blindness_ids(_state_graph(filing_status="Married/Joint", **common))
    separate = _blindness_ids(_state_graph(filing_status="Married/Sep", **common))
    assert joint == _graph_records(state, 2025)
    assert separate == ([] if state in _JOINT_ONLY else _GRAPH_RECORDS[state])


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_colorado_records_the_addback_only_above_the_threshold(year):
    """Structural: the DR 0104 line 4 addback record follows the $300,000 bound."""
    common = dict(year=year, state="CO", filing_status="Single", filer_blind=True)
    at = _blindness_ids(_graph(**common, w2_income=300_000))
    above = _blindness_ids(_graph(**common, w2_income=300_001))
    assert at == []
    assert above == ["co.dr_0104.line_4.deduction_addback_not_computed"]


_ME_PHASEOUT_THRESHOLD = {
    (2024, "Single"): 97_150,
    (2024, "Married/Sep"): 97_150,
    (2024, "Head_of_House"): 145_750,
    (2024, "Married/Joint"): 194_300,
    (2024, "Widow(er)"): 194_300,
    (2025, "Single"): 100_000,
    (2025, "Married/Sep"): 100_000,
    (2025, "Head_of_House"): 150_000,
    (2025, "Married/Joint"): 200_050,
    (2025, "Widow(er)"): 200_050,
}
"""Form 1040ME line 17 worksheet line 2 (2024 and 2025 instructions, p.4)."""


def _maine_line_17(**kwargs) -> float:
    runtime, _ = GraphBackend()._create_evaluator(TaxReturnInput(state="ME", **kwargs))
    return runtime.eval("me_1040me_L19_deduction")


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("filing_status", STATUSES)
@pytest.mark.parametrize("age", [False, True])
def test_maine_filer_blind_adds_one_box_to_line_17(year, filing_status, age):
    """Structural: below the phase-out, filer_blind raises 1040ME line 17 by one box."""
    common = dict(
        year=year,
        filing_status=filing_status,
        w2_income=_ME_PHASEOUT_THRESHOLD[(year, filing_status)],
        filer_65_or_older=age,
    )
    more = _maine_line_17(**common, filer_blind=True)
    fewer = _maine_line_17(**common)
    assert more - fewer == pytest.approx(PER_BOX[(year, filing_status)], abs=1e-6)


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("filing_status", MARRIED)
def test_maine_spouse_blind_adds_one_box_to_line_17(year, filing_status):
    """Structural: spouse_blind adds one box to 1040ME line 17.

    It counts on a joint return, and on a separate one as spouse_65_or_older
    does (the spouse's exemption claimed, the chart's note).
    """
    common = dict(
        year=year,
        filing_status=filing_status,
        w2_income=_ME_PHASEOUT_THRESHOLD[(year, filing_status)],
        filer_blind=True,
    )
    more = _maine_line_17(**common, spouse_blind=True)
    fewer = _maine_line_17(**common)
    age = _maine_line_17(**common, spouse_65_or_older=True)
    assert more - fewer == pytest.approx(PER_BOX[(year, filing_status)], abs=1e-6)
    assert more == age


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("filing_status", STATUSES)
def test_maine_blind_return_records_no_blindness_assumption(year, filing_status):
    """Structural: Maine applies its blind boxes, so a blind return records none."""
    married = filing_status in MARRIED
    result = _graph(
        year=year,
        state="ME",
        filing_status=filing_status,
        w2_income=60_000,
        filer_blind=True,
        spouse_blind=married,
    )
    assert [a.id for a in result.assumptions if "blind" in a.id] == []


@pytest.mark.requires_graph
def test_state_record_carries_its_state_and_no_input_path():
    """Structural: a blindness record names its state and no input replaces it yet."""
    result = _graph(year=2025, state="OR", filing_status="Single", filer_blind=True)
    records = [a for a in result.assumptions if a.id in BLINDNESS_IDS]
    assert {(a.state, a.input_path) for a in records} == {("OR", None)}
    assert all(a.text for a in records)


_OTS_2023_RECORDS = {
    "CA": ["ca.form_540.line_8.blind_exemption_credit_not_applied"],
    "MA": ["ma.form_1.line_2d.blindness_exemption_not_applied"],
    "NJ": ["nj.nj_1040.line_8.blind_exemption_not_applied"],
    "VA": ["va.form_760.line_12.blind_exemption_not_applied"],
    "NY": [],
    "NC": [],
    "OH": [],
    "PA": [],
}


_PROVISION_CITES = {
    "ar.ar1000f.line_7a.blind_personal_credit_not_applied": ("$29", "line 7A"),
    "dc.d40.line_18.blind_standard_deduction_not_applied": ("G-1", "line 18"),
    "de.pit_res.line_21.blind_standard_deduction_not_applied": ("$2,500", "line 21"),
    "hi.n11.line_25.disability_exemption_not_applied": ("$7,000", "line 25"),
    "ia.ia_1040.line_8.blind_exemption_credit_not_applied": ("$20", "line 8"),
    "id.form_40.line_16.blind_standard_deduction_not_applied": ("12b", "line 16"),
    "ky.form_740.blind_personal_tax_credit_not_applied": ("$40", "line 17"),
    "la.it540.line_6.blind_exemption_not_applied": ("6A", "6B"),
    "nd.nd_1.line_1b.federal_blind_deduction_not_applied": ("federal", "line 1b"),
    "ne.form_1040n.line_6.blind_standard_deduction_not_applied": ("2a", "line 6"),
    "nh.dp10.line_8.blind_exemption_not_applied": ("$1,200", "line 8"),
    "nm.pit_adj.line_13.blind_exemption_not_applied": ("$8,000", "line 13"),
    "ok.form_511.line_11.blind_exemption_not_applied": ("$1,000", "line 11"),
    "vt.in111.line_4.blind_standard_deduction_not_applied": ("federal", "line 4"),
}

_PER_YEAR_AMOUNTS = {
    "dc.d40.line_18.blind_standard_deduction_not_applied": {
        2024: ("$1,950", "$1,550"),
        2025: ("$2,000", "$1,600"),
    },
    "id.form_40.line_16.blind_standard_deduction_not_applied": {
        2024: ("$1,950", "$1,550"),
        2025: ("$2,000", "$1,600"),
    },
    "nd.nd_1.line_1b.federal_blind_deduction_not_applied": {
        2024: ("$1,950", "$1,550"),
        2025: ("$2,000", "$1,600"),
    },
    "ne.form_1040n.line_6.blind_standard_deduction_not_applied": {
        2024: ("$1,950", "$1,600"),
        2025: ("$2,000", "$1,650"),
    },
    "vt.in111.line_4.blind_standard_deduction_not_applied": {
        2024: ("$1,200",),
        2025: ("$1,250",),
    },
}


@pytest.mark.parametrize("ident", sorted(_PROVISION_CITES))
def test_researched_record_text_names_the_provision(ident):
    """Structural: each researched record names its form line and amount for its years."""
    (provision,) = [p for p in state_facts.BLINDNESS_PROVISIONS if p.ident == ident]
    years = [2024] if provision.state in ("IA", "LA", "NH") else [2024, 2025]
    assert sorted(provision.texts) == years
    for year in years:
        text = provision.text(year)
        assert all(cite in text for cite in _PROVISION_CITES[ident])
        assert all(
            amount in text for amount in _PER_YEAR_AMOUNTS.get(ident, {}).get(year, ())
        )
        if provision.state == "LA":
            assert "$1,000" not in text


def _served_state_years() -> set[tuple[str, int]]:
    years = set(routing.GRAPH_YEARS) | set(routing.OTS_YEARS)
    return {
        (state.value, year)
        for state in OTSState
        if state.value is not None
        for year in years
        if routing.graph_covers(year, state) or routing.ots_serves(year, state)
    }


def test_no_served_state_year_is_unresearched():
    """Structural: no served state-year carries the not-researched record."""
    unresearched = set()
    for state, year in _served_state_years():
        for status in ("Single", "Married/Joint"):
            row = state_facts.FactRow(
                year=year, state=state, status=status, engine=None
            )
            records = state_facts.state_blindness_assumptions(
                row, {"filer_blind": True, "spouse_blind": True}
            )
            if any(r.id == state_facts.BLINDNESS_NOT_RESEARCHED_ID for r in records):
                unresearched.add((state, year))
    assert unresearched == set()


def test_no_provision_and_federal_flow_states_record_nothing():
    """Structural: researched state-years without a provision of their own are silent."""
    silent = state_facts.BLINDNESS_NO_PROVISION | state_facts.BLINDNESS_THROUGH_FEDERAL
    for state, year in silent:
        if (state, year) not in _served_state_years():
            continue
        row = state_facts.FactRow(
            year=year, state=state, status="Married/Joint", engine=None
        )
        records = state_facts.state_blindness_assumptions(
            row, {"filer_blind": True, "spouse_blind": True}
        )
        assert records == [], (state, year)


@pytest.mark.requires_ots
@pytest.mark.parametrize("state", sorted(_OTS_2023_RECORDS))
def test_ots_2023_state_records_for_a_blind_filer(state):
    """Structural: OTS 2023 state returns record what their template leaves unset."""
    common = dict(year=2023, state=state, filing_status="Single", w2_income=60_000)
    blind = tenforty.evaluate_return(**common, filer_blind=True)
    assert _blindness_ids(blind) == _OTS_2023_RECORDS[state]
    assert _blindness_ids(tenforty.evaluate_return(**common)) == []


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    ("state", "expected"),
    [
        ("CA", ["ca.form_540.line_8.blind_exemption_credit_not_applied"]),
        ("MA", ["ma.form_1.line_2d.blindness_exemption_not_applied"]),
        ("NY", []),
    ],
)
def test_ots_earlier_years_record_for_their_states(state, expected):
    """Structural: OTS 2019 state returns record the provision their template leaves unset."""
    common = dict(year=2019, state=state, filing_status="Single", w2_income=60_000)
    assert _blindness_ids(tenforty.evaluate_return(**common, filer_blind=True)) == (
        expected
    )


@pytest.mark.requires_ots
def test_batch_rows_carry_the_blindness_record_as_json():
    """Structural: a batch row carries the scalar's blindness record as JSON."""
    frame = tenforty.evaluate_returns(
        year=[2023, 2023],
        state=["CA", "CA"],
        filing_status=["Single", "Single"],
        w2_income=[60_000, 60_000],
        filer_blind=[True, False],
        mode="zip",
    )
    blind, sighted = frame["assumptions"].to_list()
    ids = [state_facts.Assumption.from_json(item).id for item in blind]
    assert "ca.form_540.line_8.blind_exemption_credit_not_applied" in ids
    assert not any(
        state_facts.Assumption.from_json(item).id in BLINDNESS_IDS for item in sighted
    )


_AUTO_SWITCH = dict(
    year=2024,
    filing_status="Married/Joint",
    spouse_65_or_older=True,
    incentive_stock_option_gains=133_301.0,
    itemized_deductions=30_751.0,
)


@pytest.mark.requires_graph
@pytest.mark.filterwarnings("ignore::DeprecationWarning")
def test_auto_switches_election_when_a_blind_box_makes_the_standard_larger():
    """Pin the published "Auto" contract where the box raises total tax.

    Structural: no tax value here comes from an oracle. "Auto" takes the
    larger deduction. 2024 MFJ with the spouse's age box: the standard
    deduction is 29,200 + 1,550 = 30,750 (2024 Form 1040 instructions, chart
    p.34), below the 30,751 itemized, so Auto itemizes; the blind box adds
    1,550, the standard deduction (32,300) becomes larger, and Auto switches.
    Form 6251 line 2a adds the standard deduction back, so AMTI rises and
    total tax goes up. Choosing the minimum-tax election instead would be a
    separate product decision (tenforty-z31).

    Why the tax rises, as a retrospective explanation written after the
    behaviour was observed (not independent evidence, so no amount is
    asserted), from the 2024 Form 6251 instructions (exemption 133,300 MFJ;
    26% rate):
    - after: line 1 is 0 - 32,300 = -32,300 (wages 0); line 2a adds back the
      32,300 standard deduction; line 2i adds the 133,301 ISO spread; AMTI
      133,301 less the 133,300 exemption is 1; 26% of 1 is 0.26; regular tax 0.
    - before: the legacy itemized_deductions convention on the graph counts
      the whole 30,751 as reducing AMTI (reported in result.assumptions), so
      AMTI is 133,301 - 30,751 = 102,550, under the exemption: 0.00.

    The spouse is 65 and AGI is 0, so the credit for the elderly (Schedule R
    box 7, tentative credit 15% of 5,000) is limited only by line 18, which
    includes the AMT (Credit Limit Worksheet line 1), and takes the 0.26 back
    to 0. The rise is therefore asserted on federal_amt, the line the election
    moves; total tax keeps the forced-election equalities.
    """

    def run(election, blind):
        return _graph(**_AUTO_SWITCH, standard_or_itemized=election, filer_blind=blind)

    for blind in (False, True):
        forced = {e: run(e, blind) for e in ("Itemized", "Standard")}
        auto = run("Auto", blind)
        chosen = "Standard" if blind else "Itemized"
        assert auto.federal_total_tax == forced[chosen].federal_total_tax
        assert auto.federal_taxable_income == forced[chosen].federal_taxable_income

    for election in ("Itemized", "Standard"):
        assert (
            run(election, True).federal_total_tax
            <= run(election, False).federal_total_tax
        )
    before = run("Auto", False).federal_amt
    after = run("Auto", True).federal_amt
    assert after > before


_ME_SPOUSE_EXEMPTION_ID = "me.form_1040me.line_13.spouse_exemption_not_included"
_ME_TWO_EXEMPTIONS = {2024: 10_000.0, 2025: 10_300.0}
"""Form 1040ME line 18 for two line 13 exemptions, $5,000 or $5,150 each
(2024 instructions p.4, 2025 p.4); docs/states/ME.md gives the same totals."""


def _me_records(**kwargs) -> list[str]:
    result = _graph(year=kwargs.pop("year"), state="ME", w2_income=70_000, **kwargs)
    return [a.id for a in result.assumptions if a.id == _ME_SPOUSE_EXEMPTION_ID]


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("flag", ["spouse_blind", "spouse_65_or_older"])
def test_maine_separate_spouse_box_reports_the_missing_exemption(year, flag):
    """Structural: a Maine MFS spouse box without the two-exemption total is reported."""
    common = dict(year=year, filing_status="Married/Sep", **{flag: True})
    assert _me_records(**common) == [_ME_SPOUSE_EXEMPTION_ID]
    supplied = dict(common, dependent_exemptions=_ME_TWO_EXEMPTIONS[year])
    assert _me_records(**supplied) == []


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_maine_spouse_exemption_record_only_on_a_separate_spouse_box(year):
    """Structural: no record on a joint return or a separate return with no spouse box."""
    joint = dict(year=year, filing_status="Married/Joint")
    assert _me_records(**joint, spouse_blind=True, spouse_65_or_older=True) == []
    assert _me_records(year=year, filing_status="Married/Sep", filer_blind=True) == []
    for status in NOT_MARRIED:
        assert _me_records(year=year, filing_status=status, filer_blind=True) == []


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_maine_separate_spouse_exemption_total_lowers_taxable_income(year):
    """Structural: the documented total adds exactly the spouse's exemption."""
    common = dict(
        year=year,
        state="ME",
        filing_status="Married/Sep",
        w2_income=70_000,
        spouse_blind=True,
    )
    one = _graph(**common)
    two = _graph(**common, dependent_exemptions=_ME_TWO_EXEMPTIONS[year])
    assert one.state_taxable_income - two.state_taxable_income == pytest.approx(
        _ME_TWO_EXEMPTIONS[year] / 2, abs=1e-6
    )


@pytest.mark.parametrize(
    ("state", "ident"),
    [
        ("AR", "ar.ar1000f.line_7a.blind_personal_credit_not_applied"),
        ("HI", "hi.n11.line_25.disability_exemption_not_applied"),
        ("NM", "nm.pit_adj.line_13.blind_exemption_not_applied"),
        ("ND", "nd.nd_1.line_1b.federal_blind_deduction_not_applied"),
    ],
)
def test_spouse_only_separate_return_is_a_possible_omission(state, ident):
    """Structural: a spouse-only box on a separate return is conditional on state rules.

    North Dakota's record concerns the federal deduction itself, so it carries
    no such caveat.
    """
    row = state_facts.FactRow(year=2025, state=state, status="Married/Sep", engine=None)
    (spouse_only,) = state_facts.state_blindness_assumptions(
        row, {"spouse_blind": True}
    )
    (with_filer,) = state_facts.state_blindness_assumptions(
        row, {"filer_blind": True, "spouse_blind": True}
    )
    joint = state_facts.FactRow(
        year=2025, state=state, status="Married/Joint", engine=None
    )
    (joint_spouse,) = state_facts.state_blindness_assumptions(
        joint, {"spouse_blind": True}
    )
    assert spouse_only.id == with_filer.id == joint_spouse.id == ident
    caveat = state_facts.SEPARATE_SPOUSE_CAVEAT
    assert caveat not in with_filer.text
    assert caveat not in joint_spouse.text
    assert (caveat in spouse_only.text) == (state != "ND")


_ME_HALF_DOLLAR_EDGES = {
    # year: (a cent below the rounding edge, the edge); line 18 rounds the
    # supplied total to whole dollars, half up (MEME1040_2024/2025.hs).
    2024: (9_999.49, 9_999.50),
    2025: (10_299.49, 10_299.50),
}


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("flag", ["spouse_blind", "spouse_65_or_older"])
def test_maine_spouse_exemption_record_follows_the_rounded_total(year, flag):
    """Structural: the record goes exactly where the rounded total reaches two exemptions.

    A cent below the half-dollar edge rounds to one dollar short: the record
    stays and taxable income is $1 above the two-exemption figure; at the edge
    the total rounds up to the full amount and the record goes.
    """
    below, edge = _ME_HALF_DOLLAR_EDGES[year]
    common = dict(
        year=year,
        state="ME",
        filing_status="Married/Sep",
        w2_income=70_000,
        **{flag: True},
    )
    full = _graph(**common, dependent_exemptions=_ME_TWO_EXEMPTIONS[year])
    short = _graph(**common, dependent_exemptions=below)
    rounded_up = _graph(**common, dependent_exemptions=edge)
    short_ids = [a for a in short.assumptions if a.id == _ME_SPOUSE_EXEMPTION_ID]
    assert [a.value for a in short_ids] == ["below_two_exemptions"]
    assert not [a for a in rounded_up.assumptions if a.id == _ME_SPOUSE_EXEMPTION_ID]
    assert rounded_up.state_taxable_income == full.state_taxable_income
    assert short.state_taxable_income - full.state_taxable_income == pytest.approx(
        1.0, abs=1e-6
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_maine_spouse_exemption_record_wording(year):
    """Structural: the default says one exemption; an incomplete total says so."""
    common = dict(
        year=year,
        state="ME",
        filing_status="Married/Sep",
        w2_income=70_000,
        spouse_blind=True,
    )
    total = _ME_TWO_EXEMPTIONS[year]

    def record(**kwargs):
        result = _graph(**common, **kwargs)
        (found,) = [a for a in result.assumptions if a.id == _ME_SPOUSE_EXEMPTION_ID]
        return found

    default = record()
    assert default.value == "one_exemption"
    assert "line 13 counts one exemption by default" in default.text
    assert f"up to ${total / 2:,.0f}" in default.text
    partial = record(dependent_exemptions=7_000)
    assert partial.value == "below_two_exemptions"
    assert "($7,000 after rounding to whole dollars) is used as given" in partial.text
    assert f"less than the two-exemption total of ${total:,.0f}" in partial.text
    assert f"up to ${total - 7_000:,.0f}" in partial.text
    assert "by default" not in partial.text
    seven = _graph(**common, dependent_exemptions=7_000)
    full = _graph(**common, dependent_exemptions=total)
    assert seven.state_taxable_income - full.state_taxable_income == pytest.approx(
        total - 7_000, abs=1e-6
    )

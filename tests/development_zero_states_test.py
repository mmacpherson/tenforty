"""State declarations and controls for full-year residents. See states/zero-2026/evidence.md."""

import csv
import hashlib
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

import tenforty as tf
from tenforty import UnsupportedReturnError, evaluate_return, evaluate_returns
from tenforty.federal.preparation import _result
from tenforty.federal.projection import _checked_projection, _projection_axes
from tenforty.federal.rates import _outputs, _planning_runtime, _rate
from tenforty.models import Assumption
from tests.development_runner import DevelopmentRefusalError, load_development_year
from tests.fixtures.development_preparation import (
    BusinessPolicy,
    CombinedFacts,
    WageOwners,
)
from tests.fixtures.development_rates import marginal_rate_2026, marginal_rates_2026
from tests.fixtures.development_routing import PrivateRoutes, with_state
from tests.fixtures.development_solve import solve_2026

pytestmark = pytest.mark.requires_graph
STATES = "AK FL NV SD TN TX WA WY".split()
WA_NOTICE = "wa.capital_gains_excise_tax_not_included"


@pytest.fixture(scope="module")
def routes():
    """Route only the declarations in the authenticated development pair."""
    return PrivateRoutes.from_manifest(load_development_year(2026))


def _request(loaded, *, joint=False, profit=0, **extra):
    coverage = loaded.coverage
    gains = any(
        k in extra for k in ("short_term_capital_gains", "long_term_capital_gains")
    )
    policy = coverage["preferential_income" if gains else "ordinary_income"]
    flags = dict.fromkeys(policy["confirmations"], True)
    spouse = 45000 if joint else None
    args = dict(
        year=2026,
        filing_status="Married/Joint" if joint else "Single",
        w2_income=90000 if joint else 65000,
        eitc_eligible=False,
        **extra,
    )
    business = None
    if profit:
        del flags["NoQBIOrCarryovers"]
        active = dict.fromkeys(coverage["business_extension"]["confirmations"], True)
        if joint:
            args.update(
                filer_self_employment_income=profit,
                spouse_self_employment_income=0,
                filer_social_security_wages=45000,
                spouse_social_security_wages=45000,
            )
        else:
            active["CoveredWagesEqualCappedBox1"] = True
            args["self_employment_income"] = profit
        business = BusinessPolicy(active, False)
    return CombinedFacts(
        WageOwners(45000 if joint else 65000, spouse, spouse),
        ordinary=flags,
        business=business,
        gains=dict.fromkeys(policy["gain_confirmations"], True) if gains else None,
    ), args


@pytest.mark.parametrize("code", STATES)
def test_readiness_requires_declared_line(routes, code, monkeypatch):
    """A wrong node, duplicate, missing form or missing statement closes that route."""
    assert routes.ready == {2026: frozenset({None, *STATES})}
    from tenforty.federal import preparation as development_preparation

    evaluate = development_preparation._evaluate_prepared
    observed = []

    def record_outputs(*args, additional_outputs, **kwargs):
        observed.append(additional_outputs["state_tax"])
        return evaluate(*args, additional_outputs=additional_outputs, **kwargs)

    monkeypatch.setattr(development_preparation, "_evaluate_prepared", record_outputs)
    facts, args = _request(routes.loaded)
    routes.scalar(facts, state=code, **args)
    name = code.lower()
    assert observed == [f"{name}_notax_L1_{name}_tax"]
    form = name + "_notax"
    manifest = routes.loaded.manifest
    inventory = manifest["inventory"]
    (entry,) = [row for row in inventory if row["form"] == form]
    (declaration,) = entry["no_individual_income_tax"]
    assert declaration["node"] == f"{form}_L1_{name}_tax"
    assert "2026" in declaration["statement"]
    if code == "WA":
        assert "capital gains excise tax" in declaration["statement"]
    for replacements in (
        [],
        [entry, entry],
        [
            entry
            | {"no_individual_income_tax": [declaration | {"node": "us_1040_L24a"}]}
        ],
        [entry | {"no_individual_income_tax": [declaration | {"statement": ""}]}],
    ):
        modified = manifest | {
            "inventory": [r for r in inventory if r != entry] + replacements
        }
        private = PrivateRoutes.from_manifest(replace(routes.loaded, manifest=modified))
        with pytest.raises(UnsupportedReturnError, match=code):
            private.select(2026, code, allow_unvalidated=True)
        assert private.select(2026) == "graph"
        with monkeypatch.context() as patch:
            patch.setattr(
                "tenforty.federal.projection._year",
                lambda loaded=private.loaded: loaded,
            )
            with pytest.raises(RuntimeError, match=code):
                evaluate_return(state=code, **args)


@pytest.mark.parametrize("backend", ["auto", "graph"])
@pytest.mark.parametrize("joint", [False, True])
@pytest.mark.parametrize(
    ("state", "inputs"),
    [
        *((state, {}) for state in STATES),
        ("AK", dict(taxable_interest=4000)),
        ("AK", dict(schedule_1_income=1000)),
        ("FL", dict(profit=35000)),
        ("NV", dict(profit=50000)),
        ("NV", dict(qualified_overtime=20000)),
        ("SD", dict(ordinary_dividends=5000, long_term_capital_gains=80000)),
        ("TN", dict(taxable_interest=20000, ordinary_dividends=15000)),
        ("TX", dict(profit=60000)),
        ("TX", dict(rental_income=12000)),
        ("WA", dict(long_term_capital_gains=1_000_000)),
        ("WA", dict(long_term_capital_gains=25000)),
        ("WA", dict(long_term_capital_gains=Decimal("0.01"))),
        ("WA", dict(short_term_capital_gains=25000)),
        ("WA", dict(long_term_capital_gains=-25000)),
        ("WA", dict(profit=50000)),
        ("WY", dict(taxable_interest=3000, rental_income=8000, profit=50000)),
    ],
)
def test_resident(routes, state, inputs, joint, backend):
    """Compare all federal fields with a fresh federal-only evaluation."""
    facts, args = _request(routes.loaded, joint=joint, backend=backend, **inputs)
    federal = routes.scalar(facts, **args)
    result = routes.scalar(facts, state=state, **args)
    assert result.state_total_tax == 0
    assert result.state_adjusted_gross_income == result.state_taxable_income == 0
    assert result.state_effective_tax_rate is result.state_tax_bracket is None
    assert result.total_tax == federal.federal_total_tax
    assert result.model_dump(exclude={"assumptions"}) == federal.model_dump(
        exclude={"assumptions"}
    )
    if inputs.get("schedule_1_income"):
        without_payment = routes.scalar(
            facts, state=state, **(args | {"schedule_1_income": 0})
        )
        assert (
            result.federal_adjusted_gross_income
            - without_payment.federal_adjusted_gross_income
            == inputs["schedule_1_income"]
        )
    if inputs.get("profit"):
        assert result.federal_se_tax > 0 and result.federal_qbi_deduction > 0
    notice = state == "WA" and inputs.get("long_term_capital_gains", 0) > 0
    assert [(r.id, r.state, r.value) for r in result.assumptions] == (
        [(WA_NOTICE, "WA", "not_included")] if notice else []
    )
    if notice:
        assert "excise tax" in result.assumptions[0].text


@pytest.mark.parametrize("state", STATES)
def test_rates_and_solve(routes, state):
    """State-only tangents vanish. The inverse search is still federal-only."""
    facts, args = _request(routes.loaded)
    loaded = routes.loaded
    assert (
        marginal_rate_2026(loaded, facts, **args, state=state, output="state_total_tax")
        == 0
    )
    federal = marginal_rates_2026(loaded, facts, **args)
    assert federal["w2_income"] > 0
    assert marginal_rates_2026(loaded, facts, state=state, **args) == federal
    rates = marginal_rates_2026(
        loaded, facts, state=state, output="state_total_tax", **args
    )
    assert rates == {k: None if v is None else 0 for k, v in federal.items()}
    with pytest.raises(UnsupportedReturnError, match=state):
        solve_2026(loaded, facts, state=state, target_tax=5000, **args)


@pytest.mark.parametrize("backend", ["auto", "graph"])
def test_mixed_batch(routes, backend):
    """Keep row identity and limit the disclosure to the Washington gain row."""
    facts, args = _request(routes.loaded, long_term_capital_gains=25000)
    del args["year"]
    years = [2024, *([2026] * len(STATES)), 2025]
    states = ["TX", *STATES, "AK"]
    frame = routes.batch(facts, years, states, backend=backend, mode="zip", **args)
    public = evaluate_returns(years, states, backend=backend, mode="zip", **args)
    assert public["state"].to_list() == states
    assert public["total_tax"].to_list() == frame["total_tax"].to_list()
    assert frame["state"].to_list() == states
    assert frame["year"].to_list() == years
    for i in (0, -1):
        assert frame.row(i, named=True) == evaluate_returns(
            years[i], states[i], backend=backend, **args
        ).row(0, named=True)
    for i, code in enumerate(STATES, 1):
        row = frame.row(i, named=True)
        assert row["total_tax"] == row["federal_total_tax"]
        assert row["state_total_tax"] == 0
        assert [Assumption.from_json(item).id for item in row["assumptions"]] == (
            [WA_NOTICE] if code == "WA" else []
        )
    for code in ("NH", "CA"):
        with pytest.raises(UnsupportedReturnError, match=code):
            routes.batch(
                facts,
                2026,
                ["FL", code],
                backend=backend,
                allow_unvalidated=True,
                **args,
            )


def test_controls(routes):
    """No OTS, unmodeled state adjustments or extra state facts."""
    facts, args = _request(routes.loaded)
    with pytest.raises(UnsupportedReturnError, match="OTS"):
        routes.scalar(facts, state="FL", backend="ots", **args)
    with (
        pytest.warns(DeprecationWarning, match="state_adjustment"),
        pytest.raises(DevelopmentRefusalError) as error,
    ):
        routes.scalar(facts, state="FL", state_adjustment=1, **args)
    assert error.value.field == "state_adjustment"
    with pytest.raises(UnsupportedReturnError, match="state facts"):
        routes.scalar(facts, state="AK", state_facts=(), **args)


@pytest.mark.parametrize("code", STATES)
def test_scalar_projection(code):
    """Read the same output and carry the WA record beside federal assumptions."""
    args = dict(year=2026, w2_income=65000, long_term_capital_gains=25000)
    loaded = load_development_year(2026)
    values, estimate, prepared, _, federal = _checked_projection(**args)
    state_point = with_state(loaded, values | {"state": code}, prepared)
    point = _result(loaded, state_point)
    assert point.total_tax == federal.total_tax
    assert tuple(r for r in point.assumptions if r.state is None) == federal.assumptions
    assert [r.id for r in point.assumptions if r.state] == (
        [WA_NOTICE] if code == "WA" else []
    )
    exact = _planning_runtime(loaded, state_point, values)
    seeds = _projection_axes(values, estimate, "total_tax")["w2_income"]

    def slope(output):
        return _rate(exact, _outputs(loaded, state_point, output), "w2_income", seeds)

    assert slope("state_total_tax") == 0
    assert slope("total_tax") == slope("federal_total_tax")
    assert _outputs(loaded, state_point, "state_total_tax") == [
        state_point.state_tax_node
    ]
    public = evaluate_return(**args, state=code)
    assert public.model_dump(exclude={"assumptions"}) == point.model_dump(
        exclude={"assumptions"}
    )
    assert tuple(r for r in public.assumptions if r.state) == point.assumptions
    assert (
        tuple(r for r in public.assumptions if not r.state)
        == evaluate_return(**args).assumptions
    )
    assert tf.marginal_rate(**args, state=code, output="state_total_tax") == slope(
        "state_total_tax"
    )
    assert tf.marginal_rate(**args, state=code) == slope("total_tax")
    rates = tf.marginal_rates(**args)
    assert tf.marginal_rates(**args, state=code) == rates
    assert tf.marginal_rates(**args, state=code, output="state_total_tax") == {
        k: None if v is None else 0 for k, v in rates.items()
    }


DISPOSITIONS = Path(__file__).parent / "fixtures/states/zero-2026/cases.csv"
with DISPOSITIONS.open(encoding="utf-8") as stream:
    CASES = list(csv.DictReader(stream))


def test_disposition_source():
    """Pin all 25 independent controls in both filing statuses."""
    assert (
        hashlib.sha256(DISPOSITIONS.read_bytes()).hexdigest()
        == "de722749a1f8fc6aeb1c28d53f957515f40f034d569af25a2cfc202577ab7703"
    )
    assert len(CASES) == 50
    assert {r["state"] for r in CASES} == set(STATES)


def _resident_request(loaded, row):
    inputs = {
        name: Decimal(row[field])
        for name, field in {
            "qualified_overtime": "overtime_in_wages",
            "taxable_interest": "taxable_interest",
            "ordinary_dividends": "ordinary_dividends",
            "schedule_1_income": "ak_pfd",
            "profit": "schedule_c_profit",
            "rental_income": "rental_income_net",
            "long_term_capital_gains": "long_term_capital_gain",
            "short_term_capital_gains": "short_term_capital_gain",
        }.items()
        if Decimal(row[field])
    }
    joint = {"single": False, "mfj": True}[row["filing_status"]]
    assert Decimal(row["wages_taxpayer"]) == (45000 if joint else 65000)
    assert Decimal(row["wages_spouse"]) == (45000 if joint else 0)
    return _request(loaded, joint=joint, **inputs)


@pytest.mark.parametrize("row", CASES, ids=lambda row: row["case_id"])
def test_independent_disposition(routes, row):
    """Compare both declarations and the individual tax due for each resident."""
    state = row["state"]
    facts, args = _resident_request(routes.loaded, row)
    result = routes.scalar(facts, state=state, **args)
    form = state.lower() + "_notax"
    (entry,) = (r for r in routes.loaded.manifest["inventory"] if r["form"] == form)
    (declaration,) = entry["no_individual_income_tax"]
    public = evaluate_return(state=state, **args)
    federal = evaluate_return(**args)
    released = evaluate_return(**(args | {"state": state, "year": 2025}))
    assert public.model_dump(exclude={"assumptions"}) == federal.model_dump(
        exclude={"assumptions"}
    )
    assert tuple(r for r in public.assumptions if not r.state) == federal.assumptions
    assert [r for r in public.assumptions if r.state] == [
        r for r in released.assumptions if r.state
    ]
    batch = evaluate_returns(state=state, **args).row(0, named=True)
    assert [Assumption.from_json(item) for item in batch["assumptions"]] == list(
        public.assumptions
    )
    for field in type(public).model_fields:
        if field.startswith("state_"):
            assert batch[field] == getattr(public, field) == getattr(released, field)
    assert public.state_total_tax == Decimal(row["state_individual_income_tax_due"])
    assert public.total_tax == public.federal_total_tax == batch["total_tax"]
    assert declaration["statement"] in str(tf.guide(year=2026, state=state))
    assert state in tf.guide(year=2026).summary
    assert row["state_individual_income_tax_exists_2026"] == "no"
    assert "imposes no individual income tax for 2026." in declaration["statement"]
    assert row["state_income_tax_return_required"] == "no"
    assert (
        "No state individual income tax return is required." in declaration["statement"]
    )
    assert result.state_total_tax == Decimal(row["state_individual_income_tax_due"])
    assert result.total_tax == result.federal_total_tax
    if state == "WA":
        notice = [r for r in result.assumptions if r.id == WA_NOTICE]
        assert bool(notice) == (Decimal(row["long_term_capital_gain"]) > 0)
        if Decimal(row["wa_cg_excise_due"]) > 0:
            assert notice[0].value == "not_included"
            assert "State and combined tax totals exclude it" in notice[0].text
        assert notice == [r for r in released.assumptions if r.id == WA_NOTICE]


PUBLIC_CALLS = [evaluate_return, evaluate_returns, tf.marginal_rate, tf.marginal_rates]


@pytest.mark.parametrize("state", STATES)
@pytest.mark.parametrize("call", PUBLIC_CALLS)
def test_state_controls(call, state):
    """Use the released state fact and adjustment contract for every route."""
    for year in (2025, 2026):
        args = dict(year=year, state=state, w2_income=65000)
        call(**args, state_adjustment=0, state_facts=())
        with (
            pytest.warns(DeprecationWarning, match="state_adjustment"),
            pytest.raises(tf.UnsupportedInputError, match="state_adjustment"),
        ):
            call(**args, state_adjustment=1)
        with pytest.raises(tf.UnsupportedInputError, match="IN"):
            call(**args, state_facts=tf.state_facts.IN(county_code=49))
        with pytest.raises(ValueError, match="state_facts"):
            call(**args, state_facts={})


@pytest.mark.parametrize("call", PUBLIC_CALLS)
def test_federal_error_keeps_identity(call):
    """A supported state cannot mask a missing federal fact."""
    with pytest.raises(UnsupportedReturnError) as error:
        call(year=2026, state="WA", w2_income=250000, self_employment_income=10000)
    assert error.value.code == "federal_missing_fact"
    assert error.value.identifier == "qbi_is_sstb"


@pytest.mark.parametrize("call", [*PUBLIC_CALLS, tf.guide])
@pytest.mark.parametrize("state", ["IN", "NJ", "VA", "GA", "IA", "AL"])
def test_state_year_unavailable(call, state):
    """Refuse other states before calculation and even with the opt-in."""
    options = {} if call is tf.guide else {"allow_unvalidated": True}
    with pytest.raises(
        UnsupportedReturnError, match=f"2026 .*not yet available for {state}"
    ) as error:
        call(year=2026, state=state, **options)
    assert error.value.code == "state_year_unavailable"
    assert error.value.identifier == state
    assert error.value.details["year"] == 2026

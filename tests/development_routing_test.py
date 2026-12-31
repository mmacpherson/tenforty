"""Exercise federal dispatch and additional explicit household scenarios."""

import csv
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest
from pydantic import ValidationError

from tenforty import (
    BackendUnavailableError,
    FederalItemized,
    UnsupportedInputError,
    UnsupportedReturnError,
    core,
    evaluate_return,
    evaluate_returns,
    routing,
)
from tenforty.backends import get_backend
from tenforty.form_manifest import manifest_years
from tenforty.models import OTSState, OTSYear
from tests.development_runner import DevelopmentRefusalError, load_development_year
from tests.fixtures import development_routing as private
from tests.fixtures.development_preparation import (
    BatchRefusal,
    BusinessPolicy,
    CombinedFacts,
    HouseholdFacts,
    WageOwners,
    result_2026,
)

pytestmark = pytest.mark.requires_graph
BASE = dict(w2_income=50000, eitc_eligible=False)


@pytest.fixture(scope="module")
def routes():
    """Inject federal-only readiness to exercise the state gate."""
    return private.PrivateRoutes(load_development_year(2026), {2026: frozenset({None})})


def _facts(routes, wages=50000, *, business=False, retirement=False, separate=False):
    c = routes.loaded.coverage
    flags = dict.fromkeys(c["ordinary_income"]["confirmations"], True)
    if separate:
        flags["SpouseNotItemizing"] = True
    active = None
    if business:
        del flags["NoQBIOrCarryovers"]
        owner = dict.fromkeys(c["business_extension"]["confirmations"], True)
        owner["CoveredWagesEqualCappedBox1"] = True
        active = BusinessPolicy(owner, False)
    return CombinedFacts(
        WageOwners(wages),
        ordinary=flags,
        business=active,
        retirement=dict.fromkeys(c["retirement"]["confirmations"], True)
        if retirement
        else None,
    )


@pytest.mark.parametrize("backend", ["auto", "graph"])
@pytest.mark.parametrize("opt_in", [False, True])
def test_year_specific_forms(routes, backend, opt_in):
    """A state ready in another year cannot fall back, even on explicit graph."""
    options = dict(backend=backend, allow_unvalidated=opt_in)
    assert routes.select(2025, "CA", **options) == "graph"
    for state in OTSState:
        if state is OTSState.NONE:
            continue
        with pytest.raises(UnsupportedReturnError, match=state.value):
            routes.select(2026, state, **options)
    ready = replace(routes, ready={2026: frozenset({None, "CA"})})
    assert ready.select(2026, "CA", **options) == "graph"
    with pytest.raises(UnsupportedReturnError, match="MA"):
        ready.select(2026, "MA", **options)
    with pytest.raises(UnsupportedReturnError, match="state evaluator"):
        ready.scalar(_facts(routes), 2026, "CA", **BASE, **options)
    with pytest.raises(UnsupportedReturnError):
        replace(routes, ready={2026: frozenset({"CA"})}).select(2026, "CA", **options)
    with pytest.raises(UnsupportedReturnError):
        replace(routes, ready={}).select(2026, **options)
    facts = _facts(routes)
    expected = result_2026(routes.loaded, facts, 2026, **BASE)
    assert routes.scalar(facts, 2026, **BASE, **options) == expected
    assert (
        routes.batch(facts, 2026, **BASE, **options)["federal_total_tax"][0]
        == expected.federal_total_tax
    )


@pytest.mark.parametrize("backend", ["auto", "graph", "ots"])
def test_public_discovery(routes, backend):
    """The annual projection and resolved-year inventories are distinct."""
    assert routes.select(2026) == "graph"
    assert 2026 not in {year.value for year in OTSYear}
    assert 2026 not in manifest_years()
    assert 2026 in routing.AUTO_GRAPH_YEARS
    assert routing.graph_covers(2026, None)
    if backend == "ots":
        with pytest.raises(UnsupportedReturnError):
            get_backend(backend, 2026)
        return
    assert get_backend(backend, 2026).name == "graph"
    frame = evaluate_returns([2025, 2026], backend=backend, mode="zip", **BASE)
    assert frame["year"].to_list() == [2025, 2026]
    for i, year in enumerate((2025, 2026)):
        result = evaluate_return(year, backend=backend, **BASE)
        assert frame["total_tax"][i] == result.total_tax
        assert frame["assumptions"][i].to_list() == [
            a.to_json() for a in result.assumptions
        ]


@pytest.mark.parametrize("policy", ["raise", "warn", "ignore"])
@pytest.mark.parametrize(
    "options",
    [
        dict(state="CA", backend="auto"),
        dict(state="CA", backend="graph", allow_unvalidated=True),
        dict(backend="ots"),
    ],
)
def test_route_refusal_before_installation_and_evaluation(
    routes, options, policy, monkeypatch
):
    """No unavailable engine or earlier row can mask an unsupported route."""

    def unexpected(*args, **kwargs):
        pytest.fail("availability or calculation reached before routing finished")

    monkeypatch.setattr(core, "_require_available", unexpected)
    monkeypatch.setattr(core, "_evaluate_row", unexpected)
    monkeypatch.setattr(private, "_result", unexpected)
    with pytest.raises(UnsupportedReturnError, match="2026"):
        routes.scalar(_facts(routes), 2026, **BASE, on_error=policy, **options)
    with pytest.raises(UnsupportedReturnError, match="2026"):
        routes.batch(
            _facts(routes),
            [2023 if options["backend"] == "ots" else 2025, 2026],
            mode="zip",
            **BASE,
            on_error=policy,
            **options,
        )


@pytest.mark.parametrize("mode", ["zip", "cross"])
@pytest.mark.parametrize("backend", ["auto", "graph"])
def test_mixed_rows(routes, mode, backend):
    """Repeated groups retain the original position, echo and full result."""
    years = [2026, 2025, 2026]
    wages = [30000, 40000, 50000]
    pairs = (
        list(zip(years, wages, strict=True))
        if mode == "zip"
        else [(y, w) for y in years for w in wages]
    )
    facts = [_facts(routes, w) for _, w in pairs]
    frame = routes.batch(
        facts, years, w2_income=wages, eitc_eligible=False, mode=mode, backend=backend
    )
    assert frame.schema == core.BATCH_SCHEMA
    assert list(zip(frame["year"], frame["w2_income"], strict=True)) == pairs
    for i, (year, wage) in enumerate(pairs):
        args = dict(year=year, w2_income=wage, eitc_eligible=False, backend=backend)
        if year == 2025:
            assert frame.row(i, named=True) == evaluate_returns(**args).row(
                0, named=True
            )
        else:
            result = result_2026(routes.loaded, facts[i], **args)
            assert (
                frame.row(i, named=True)["federal_total_tax"]
                == result.federal_total_tax
            )


def test_preflight_both_directions(routes, monkeypatch):
    """A later admission or validation failure stops even the other year's solver."""

    def unexpected(*args, **kwargs):
        pytest.fail("evaluated a partial batch")

    monkeypatch.setattr(core, "_evaluate_row", unexpected)
    monkeypatch.setattr(private, "_result", unexpected)
    with pytest.raises(BatchRefusal) as error:
        routes.batch(
            _facts(routes),
            [2025, 2026],
            mode="zip",
            w2_income=50000,
            eitc_eligible=[False, None],
        )
    assert (error.value.row_index, error.value.field) == (1, "eitc_eligible")
    with pytest.raises(ValidationError, match="w2_income"):
        routes.batch(
            _facts(routes),
            [2026, 2025],
            mode="zip",
            w2_income=[50000, -1],
            eitc_eligible=False,
        )


def test_validation_order(routes):
    """Match the scalar and batch distinction for competing errors."""
    facts = _facts(routes)
    # Explicit graph lacks a 2023 return. No OTS installation is needed.
    for scalar, batch, year, choice in (
        (evaluate_return, evaluate_returns, 2023, "graph"),
        (
            lambda **kw: routes.scalar(facts, **kw),
            lambda **kw: routes.batch(facts, **kw),
            2026,
            "ots",
        ),
    ):
        args = dict(year=year, backend=choice, w2_income=-1, on_error="ignore")
        with pytest.raises(ValidationError, match="w2_income"):
            scalar(**args)
        with pytest.raises(UnsupportedReturnError):
            batch(**args)
        with pytest.raises(ValidationError):
            batch(**(args | dict(w2_income=float("nan"))))
        with pytest.raises(ValueError, match="same length"):
            batch(**(args | dict(year=[year, year], w2_income=[1, 2, 3], mode="zip")))
        with pytest.raises(ValueError, match="federal_itemized"):
            batch(
                **(
                    args
                    | dict(
                        federal_itemized=[FederalItemized(regular_tax=1, amt=1), None],
                        itemized_deductions=[0, 1],
                        mode="zip",
                    )
                )
            )
        with pytest.raises(ValueError, match="on_error"):
            scalar(**(args | dict(on_error="invalid")))


def test_no_ots_fallback(routes, monkeypatch):
    """An unavailable selected engine must fail before row validation in a batch."""

    def missing(engine, groups):
        assert engine == "graph"
        raise BackendUnavailableError("no graph")

    monkeypatch.setattr(core, "_require_available", missing)
    with pytest.raises(BackendUnavailableError, match="no graph"):
        routes.batch(_facts(routes), [2025, 2026], w2_income=-1)


@pytest.mark.parametrize(
    "gross,part",
    [
        ("pensions", "taxable_pensions"),
        ("ira_distributions", "taxable_ira_distributions"),
    ],
)
def test_required_taxable_zero(routes, gross, part):
    """Omission never substitutes for a supplied zero taxable part."""
    facts = _facts(routes, retirement=True)
    for year in (2025, 2026):
        args = BASE | {"year": year, gross: 1000}
        for call in (routes.scalar, routes.batch):
            with pytest.raises(ValidationError, match=part):
                call(facts, **args)
        result = routes.scalar(facts, **args, **{part: 0})
        frame = routes.batch(facts, **args, **{part: 0})
        assert frame[part][0] == 0
        assert frame["federal_total_tax"][0] == result.federal_total_tax


def test_living_answer(routes):
    """False is meaningful for separate filers with benefits in both years."""
    facts = _facts(routes, retirement=True, separate=True)
    policy = routes.loaded.coverage["retirement"]
    flags = dict(facts.ordinary)
    del flags["NoDisabilityOrNontaxableBenefits"]
    facts = replace(
        facts,
        ordinary=flags,
        retirement=dict(
            facts.retirement, **dict.fromkeys(policy["benefit_confirmations"], True)
        ),
    )
    args = BASE | dict(filing_status="Married/Sep", social_security_benefits=12000)
    for year, error in ((2025, UnsupportedInputError), (2026, DevelopmentRefusalError)):
        with pytest.raises(error, match="lived_with_spouse"):
            routes.scalar(facts, year, **args)
    frame = routes.batch(facts, [2025, 2026], **args, lived_with_spouse=False)
    assert frame["lived_with_spouse"].to_list() == [False, False]


def test_preserve_supplied_business_type(routes):
    """Both years distinguish an omitted service flag from an explicit False."""
    facts = _facts(routes, 300000, business=True)
    args = dict(w2_income=300000, self_employment_income=5000, eitc_eligible=False)
    explicit = args | dict(qbi_is_sstb=False)
    with pytest.raises(UnsupportedInputError, match="qbi_is_sstb"):
        routes.scalar(facts, 2025, **args)
    assert routes.scalar(facts, 2025, **explicit) == evaluate_return(2025, **explicit)
    with pytest.raises(DevelopmentRefusalError) as error:
        routes.scalar(facts, 2026, **args)
    assert error.value.field == "qbi_is_sstb"
    with pytest.raises(BatchRefusal) as batch:
        routes.batch(
            facts,
            [2025, 2026],
            **(args | {"self_employment_income": [0, 5000]}),
            mode="zip",
        )
    assert (batch.value.row_index, batch.value.field) == (1, "qbi_is_sstb")
    frame = routes.batch(facts, [2025, 2026], **explicit)
    assert frame["qbi_is_sstb"].to_list() == [False, False]
    assert (
        frame["federal_total_tax"][1]
        == routes.scalar(facts, 2026, **explicit).federal_total_tax
    )


def test_state_and_federal_zip(routes):
    """Route a released state beside the private federal return."""
    facts = _facts(routes)
    assert routes.scalar(facts, **BASE) == evaluate_return(2025, **BASE)
    frame = routes.batch(facts, [2025, 2026], ["CA", None], mode="zip", **BASE)
    assert frame.row(0, named=True) == evaluate_returns(2025, "CA", **BASE).row(
        0, named=True
    )
    assert frame.row(1, named=True) == routes.batch(facts, 2026, **BASE).row(
        0, named=True
    )


@pytest.mark.parametrize("years", [[2025, 2026], [2026, 2025]])
def test_competing_validation_errors(routes, years):
    """The first group wins regardless of which year is private."""
    with pytest.raises(ValidationError, match="w2_income") as exc:
        routes.batch(
            _facts(routes), years, mode="zip", w2_income=[-1, 0], num_dependents=[0, -1]
        )
    assert "num_dependents" not in str(exc.value)


def test_missing_count_and_explicit_zero(routes):
    """Replay the other-dependent case S-B3 with and without the child count."""
    path = Path(__file__).parent / "fixtures/dependent-households-2026/cases.csv"
    with path.open(encoding="utf-8") as handle:
        row = next(r for r in csv.DictReader(handle) if r["id"] == "S-B3")
    single = next(
        h
        for h in routes.loaded.coverage["households"]
        if h["filing_status"] == "Single"
    )
    policy = single["dependents"]
    facts = HouseholdFacts(
        confirmations=dict.fromkeys(policy["confirm_true"], True),
        exclusions=dict.fromkeys(
            policy.get("exclude_true", single["exclude_true"]), True
        ),
        primary_box5=Decimal(row["W2_box5_primary"]),
        supplied_limit=Decimal(row["S8812_L13"]),
    )
    args = dict(w2_income=int(row["wages_total"]), num_dependents=1)
    assumption = "federal.schedule_8812.line_4.all_dependents_qualifying_children"
    assert assumption in {a.id for a in routes.scalar(facts, 2025, **args).assumptions}
    with pytest.raises(DevelopmentRefusalError) as error:
        routes.scalar(facts, 2026, **args)
    assert error.value.field == "num_ctc_dependents"
    with pytest.raises(BatchRefusal) as batch:
        routes.batch(facts, [2025, 2026], **args)
    assert (batch.value.row_index, batch.value.field) == (1, "num_ctc_dependents")
    frame = routes.batch(facts, [2025, 2026], **args, num_ctc_dependents=0)
    assert frame["num_ctc_dependents"].to_list() == [0, 0]
    for i, year in enumerate([2025, 2026]):
        explicit = routes.scalar(facts, year, **args, num_ctc_dependents=0)
        assert assumption not in {a.id for a in explicit.assumptions}
        assert frame["federal_child_tax_credit"][i] == explicit.federal_child_tax_credit


def test_eic_unknown_and_excluded(routes):
    """Explicit exclusion determines the credit even when omitted eligibility cannot."""
    facts = _facts(routes)
    assert (
        routes.scalar(facts, 2025, w2_income=50000).federal_earned_income_credit is None
    )
    with pytest.raises(DevelopmentRefusalError) as error:
        routes.scalar(facts, 2026, w2_income=50000)
    assert error.value.field == "eitc_eligible"
    frame = routes.batch(facts, [2025, 2026], **BASE)
    assert frame["federal_earned_income_credit"].to_list() == [0, 0]


def test_empty_axis_routes_cross_only(routes):
    """Cross checks its independent groups even when another axis is empty."""
    args = dict(year=2026, state="CA", w2_income=[])
    with pytest.raises(UnsupportedReturnError):
        routes.batch([], mode="cross", **args)
    empty = routes.batch([], mode="zip", **args)
    assert empty.height == 0 and empty.schema == core.BATCH_SCHEMA


@pytest.mark.parametrize(
    "options,error",
    [(dict(backend="invalid"), ValueError), (dict(allow_unvalidated=1), TypeError)],
)
def test_control_validation(routes, options, error):
    """Keep backend and opt-in checks on private and released years."""
    for year in (2025, 2026):
        with pytest.raises(error):
            routes.select(year, **options)


@pytest.mark.parametrize("year", [2030, None, "2025", 2024.5])
def test_invalid_year_gives_one_public_choice_list(year):
    """A caller sees one year field with all the supported choices."""
    with pytest.raises(ValidationError) as error:
        evaluate_return(year=year)
    (issue,) = error.value.errors()
    assert issue["loc"] == ("year",)
    assert issue["type"] == "enum"
    assert issue["msg"] == (
        "Input should be 2018, 2019, 2020, 2021, 2022, 2023, 2024, 2025 or 2026"
    )


def test_integral_float_year_in_calculations():
    """Annual columns with integral floats use the same routes and records."""
    args = dict(w2_income=60_000)
    annual = evaluate_return(year=2026, **args)
    assert evaluate_return(year=2026.0, **args) == annual
    assert evaluate_returns(year=[2025.0, 2026.0], **args).equals(
        evaluate_returns(year=[2025, 2026], **args)
    )
    for fn in (core.marginal_rate, core.marginal_rates):
        assert fn(year=2026.0, with_assumptions=True, **args) == fn(
            year=2026, with_assumptions=True, **args
        )
    assert core.solve_for_income(
        annual.total_tax, year=2026.0, with_assumptions=True
    ) == core.solve_for_income(annual.total_tax, year=2026, with_assumptions=True)


@pytest.mark.parametrize("year", [2026.5, True, "2026"])
@pytest.mark.parametrize(
    "fn",
    [
        evaluate_return,
        evaluate_returns,
        core.marginal_rate,
        core.marginal_rates,
        core.solve_for_income,
    ],
)
def test_no_coercion_to_2026(fn, year):
    """A fractional or nonnumeric year cannot select the 2026 calculation."""
    args = {"target_tax": 1000} if fn is core.solve_for_income else {}
    error = UnsupportedReturnError if fn is evaluate_returns else ValidationError
    with pytest.raises(error):
        fn(year=year, **args)

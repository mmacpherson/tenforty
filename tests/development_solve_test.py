"""Private inverse search. Independent targets come from the cited fixture rows."""

import json
from dataclasses import replace
from decimal import Decimal
from fractions import Fraction

import pytest

from tenforty.errors import GraphInputError, GraphSolverError
from tests import active_business_2026_test as businesses
from tests import ordinary_limits_2026_test as ordinary
from tests.development_runner import DevelopmentRefusalError, load_development_year
from tests.fixtures.business_lines_2026 import phase_in_request
from tests.fixtures.development_preparation import SCALAR, _prepare, result_2026
from tests.fixtures.development_solve import _at, _ratio, _setup, solve_2026
from tests.fixtures.ordinary_lines_2026 import ordinary_request

pytestmark = pytest.mark.requires_graph

WAGES = "w2_income"
INTEREST = "taxable_interest"
PROFIT = "self_employment_income"
AGI = "federal_adjusted_gross_income"


@pytest.fixture(scope="module")
def loaded():
    """Authenticate the private artifact once."""
    return load_development_year(2026)


HIGH = next(
    r
    for r in businesses.HIGH
    if r["id"] == "H4a-S-N-F10000-simplified_limit-bracket_lo"
)


def _business(loaded):
    return phase_in_request(loaded, HIGH)


@pytest.mark.parametrize(
    "axis,points",
    [
        (WAGES, [0, 0.01, 184499.99, 184500, 184500.01, 5000000]),
        (INTEREST, [0, 0.01, 10000, 1250000]),
        (PROFIT, [0, 433.13, 433.14, 1076.01, 1076.02, 1250000]),
    ],
)
def test_every_trial_assignment(loaded, axis, points):
    """Compare all rational raw bindings to fresh scalar preparation before search."""
    facts, args = _business(loaded)
    groups, runtime, request = _setup(loaded, facts, args, axis, "total_tax", 0, 128)
    for x in points:
        native = json.loads(runtime._solve_2026(json.dumps(request | {"probe": x})))
        group, values = _at(groups, args, axis, x)
        bound = SCALAR.bind(**values)
        bound.apply_defaults()
        row = _prepare(loaded, group, bound.arguments, sstb_supplied=True)
        assert {k: _ratio(v) for k, v in native.items()} == {
            k: Fraction(str(v)) for k, v in row.node_inputs.items()
        }


@pytest.mark.parametrize("axis", [WAGES, INTEREST, PROFIT])
def test_independent_agi_targets(loaded, axis):
    """Independent 1040 line 11a. See active-business-2026/high/evidence.md."""
    facts, args = _business(loaded)
    # Hold the business row's income mix fixed, start away from the supplied point.
    target = Decimal(HIGH["f1040_11a"])
    group, seed = _at(facts, args, axis, float(args[axis]) + 10)
    answer = solve_2026(
        loaded, group, target_tax=target, for_input=axis, output=AGI, **seed
    )
    assert answer.hit and answer.point.value == float(args[axis])
    assert answer.trials == 2  # Seed then exact linear planning step.


@pytest.mark.parametrize(
    "row",
    [r for r in ordinary._rows("niit") if r["id"].startswith("A-S-")],
    ids=lambda r: r["id"],
)
def test_provisional_independent_interest_targets(loaded, row):
    """1040 line 24a, ordinary-limits-2026/niit/evidence.md, including NIIT onset."""
    facts, args = ordinary._inputs(loaded, row)
    seed = args | {INTEREST: 0}
    result = solve_2026(
        loaded,
        facts,
        target_tax=Decimal(row["PROV_f1040_24a"]),
        for_input=INTEREST,
        **seed,
    )
    assert result.hit and result.point.value == float(args[INTEREST])


@pytest.mark.parametrize("axis", [WAGES, INTEREST, PROFIT])
@pytest.mark.parametrize(
    "x", [0, 0.01, 433.13, 433.14, 1076.01, 1076.02, 184500, 1250000]
)
def test_wiring_round_trip(loaded, axis, x):
    """Structural only. The target may have other local solutions."""
    facts, args = _business(loaded)
    group, row = _at(facts, args, axis, x)
    target = result_2026(loaded, group, **row).total_tax
    result = solve_2026(loaded, group, for_input=axis, target_tax=target, **row)
    assert result.hit and result.point.value == x and result.trials == 1


def test_grid_step_and_lower_tie(loaded):
    """Structural midpoint of adjacent attainable AGI outputs."""
    facts, args = ordinary_request(loaded, dict(status="S", W="80000"))
    target = result_2026(loaded, facts, **args).federal_adjusted_gross_income + 0.005
    with pytest.raises(DevelopmentRefusalError, match="adjacent cents"):
        solve_2026(loaded, facts, output=AGI, target_tax=target, **args)
    reply = solve_2026(
        loaded, facts, output=AGI, target_tax=target, on_step="closer", **args
    )
    assert not reply.hit
    assert [p.value for p in reply.neighbors] == [80000, 80000.01]
    assert reply.point == reply.neighbors[0]


def test_exact_tolerance(loaded):
    """Structural AGI identity, exactly one millionth either side of the seed."""
    facts, args = ordinary_request(loaded, dict(status="S", W="1"))
    for target in [0.999999, 1.000001, 1.000000999999]:
        assert solve_2026(loaded, facts, target_tax=target, output=AGI, **args).hit
    outside = solve_2026(
        loaded, facts, target_tax=1.000001000001, output=AGI, on_step="closer", **args
    )
    assert not outside.hit


@pytest.mark.parametrize(
    "field,value",
    [
        ("filing_status", "Married/Sep"),
        ("standard_or_itemized", "Itemized"),
        ("filer_claimable_as_dependent", True),
        ("for_input", "ordinary_dividends"),
        ("output", "federal_amt"),
        ("max_trials", 0),
        ("on_step", "ignore"),
        (PROFIT, -1),
    ],
)
def test_setup_refusals(loaded, field, value):
    """An excluded request is a named setup refusal."""
    facts, args = _business(loaded)
    with pytest.raises(DevelopmentRefusalError) as exc:
        solve_2026(loaded, facts, target_tax=0, **(args | {field: value}))
    assert exc.value.field == field


def test_missing_facts(loaded):
    """A low seed does not prove SSTB treatment immaterial over the interval."""
    facts, args = _business(loaded)
    args.pop("qbi_is_sstb")
    args[WAGES] = 100
    with pytest.raises(DevelopmentRefusalError) as exc:
        solve_2026(
            loaded,
            replace(facts, owners=replace(facts.owners, primary_box5=100)),
            target_tax=0,
            **args,
        )
    assert exc.value.field == "qbi_is_sstb"


@pytest.mark.parametrize("axis", [WAGES, PROFIT])
def test_provisional_business_tax_target(loaded, axis):
    """Independent 24a from the same Form 8995 threshold row, starting $10 below."""
    facts, args = _business(loaded)
    group, seed = _at(facts, args, axis, float(args[axis]) - 10)
    result = solve_2026(
        loaded,
        group,
        for_input=axis,
        target_tax=Decimal(HIGH["PROV_f1040_24a"]),
        **seed,
    )
    assert result.hit and result.point.value == float(args[axis])


def test_neighbor_replay_and_table_seam(loaded, monkeypatch):
    """Structural test at the Tax Table seam. Use forward values only for wiring."""
    from tests.fixtures import development_solve as private

    facts, args = ordinary_request(loaded, dict(status="S", W="116100"))
    low_facts, low_args = ordinary_request(loaded, dict(status="S", W="116099.99"))
    high = result_2026(loaded, facts, **args).total_tax
    low = result_2026(loaded, low_facts, **low_args).total_tax
    seen = []

    def replay(year, group, /, **values):
        seen.append(values[WAGES])
        assert group.owners.primary_box5 == values[WAGES]
        return result_2026(year, group, **values)

    monkeypatch.setattr(private, "result_2026", replay)
    result = solve_2026(
        loaded, facts, target_tax=(high + low) / 2, on_step="closer", **args
    )
    assert seen == [116099.99, 116100]
    assert not result.hit and result.point.value == seen[0]


def test_replay_corruption(loaded, monkeypatch):
    """Returning a value inconsistent with the native residual is an error."""
    from tests.fixtures import development_solve as private

    facts, args = ordinary_request(loaded, dict(status="S", W="80000"))

    def wrong(year, group, /, **values):
        result = result_2026(year, group, **values)
        return result.model_copy(update={AGI: result.federal_adjusted_gross_income + 1})

    monkeypatch.setattr(private, "result_2026", wrong)
    with pytest.raises(DevelopmentRefusalError, match="Replay mismatch"):
        solve_2026(loaded, facts, output=AGI, target_tax=80000, **args)


def test_limits_and_trial_refusal(loaded):
    """Budget, no bracket and an invalid probe have separate failure codes."""
    facts, args = ordinary_request(loaded, dict(status="S", W="0"))
    with pytest.raises(GraphSolverError) as budget:
        solve_2026(loaded, facts, target_tax=1, max_trials=1, **args)
    assert budget.value.code == "iteration_limit"
    with pytest.raises(GraphSolverError) as missing:
        solve_2026(loaded, facts, output=AGI, target_tax=5000001, **args)
    assert missing.value.code == "no_bracket"
    _, runtime, request = _setup(loaded, facts, args, WAGES, AGI, 1, 128)
    # The seed passes the injected guard. The next point must abort the search.
    with pytest.raises(GraphInputError) as refused:
        runtime._solve_2026(json.dumps(request | {"guards": ["wages_First"]}))
    assert refused.value.stage == "invariant"
    with pytest.raises(GraphInputError) as unsupported:
        runtime._solve_2026(json.dumps(request | {"axis": "wages_FirstMed"}))
    assert unsupported.value.code == "invalid_axis"


def test_tips_floor(loaded):
    """Fixed tips and overtime bound the wage search even for an AGI target."""
    facts, args = ordinary_request(
        loaded, dict(status="S", W="50000", tips="1500.01", overtime="100")
    )
    result = solve_2026(loaded, facts, output=AGI, target_tax=1600.01, **args)
    assert result.hit and result.point.value == 1600.01
    with pytest.raises(GraphSolverError) as outside:
        solve_2026(loaded, facts, output=AGI, target_tax=1600, **args)
    assert outside.value.code == "no_bracket"


@pytest.mark.parametrize("edge", ["lo", "hi"])
def test_provisional_qbi_cliff(loaded, edge):
    """Independent 24a, active-business-2026/minimum/evidence.md group 1b.

    Start one cent away on the same side. Crossing the minimum drops
    line 24a, so no monotonicity or uniqueness claim is possible.
    """
    row = next(
        r for r in businesses.MINIMUM if r["case_id"] == f"1b-S-W60000-Q1000-{edge}"
    )
    facts, args = _business(loaded)
    group, seed = _at(facts, args, WAGES, float(row["W"]))
    seed[PROFIT] = Decimal(row["F"]) + Decimal("-0.01" if edge == "lo" else "0.01")
    answer = solve_2026(
        loaded,
        group,
        target_tax=Decimal(row["PROV_f1040_24a"]),
        for_input=PROFIT,
        **seed,
    )
    assert answer.hit and answer.point.value == float(row["F"])


@pytest.mark.parametrize(
    "field", ["household", "gains", "investment_eic", "itemized", "retirement"]
)
def test_excluded_groups_fail_at_setup(loaded, field):
    """No amount from a second policy should be dropped to obtain an interval."""
    facts, args = _business(loaded)
    with pytest.raises(DevelopmentRefusalError) as error:
        solve_2026(loaded, replace(facts, **{field: {}}), target_tax=0, **args)
    assert (error.value.stage, error.value.field) == ("prepare", "facts." + field)


def test_off_grid_and_unequal_boxes(loaded):
    """Changing the scalar wage cannot silently replace a separate Medicare amount."""
    facts, args = ordinary_request(loaded, dict(status="S", W="30000"))
    with pytest.raises(DevelopmentRefusalError) as error:
        solve_2026(loaded, replace(facts, primary_box5=31000), target_tax=0, **args)
    assert error.value.field == "primary_box5"
    _, runtime, req = _setup(loaded, facts, args, WAGES, AGI, 1, 128)
    with pytest.raises(GraphInputError):
        runtime._solve_2026(json.dumps(req | {"probe": 0.005}))


def test_sstb_round_trip_preserves_decimal_target(loaded):
    """Wiring only. A second float parse used to change the target by one ulp."""
    row = next(
        r for r in businesses.HIGH if r["id"] == "H4a-S-S-F1500-phasein_end-bracket_hi"
    )
    facts, args = phase_in_request(loaded, row)
    point = args | {PROFIT: 164885.27}
    target = result_2026(loaded, facts, **point).total_tax
    answer = solve_2026(loaded, facts, target_tax=target, for_input=PROFIT, **args)
    assert answer.hit and answer.point.value == point[PROFIT]
    assert float(Fraction(repr(target)) + answer.point.residual) == target

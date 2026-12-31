"""Whole-cent inverse rehearsal for admitted Single ordinary returns."""

import json
import math
from dataclasses import dataclass, replace
from fractions import Fraction

from tenforty._exact_federal_qa import _ratio as _wire_ratio
from tenforty.solve_tolerance import SOLVE_TOLERANCE
from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    _filing_status_to_runtime,
    _parse_amount,
)
from tests.fixtures.development_preparation import (
    SCALAR,
    BusinessPolicy,
    CombinedFacts,
    _cents,
    result_2026,
)
from tests.fixtures.development_routing import PrivateRoutes


@dataclass(frozen=True)
class CentPoint:
    """One tried input and its signed exact residual."""

    value: float
    residual: Fraction


@dataclass(frozen=True)
class CentSolve:
    """A hit or the nearer of two locally adjacent cents."""

    point: CentPoint
    neighbors: tuple[CentPoint, ...]
    trials: int
    work: int

    @property
    def hit(self):
        """Whether the replay is within the exact acceptance tolerance."""
        return not self.neighbors


def _reject(field):
    raise DevelopmentRefusalError(
        f"{field} outside the admitted Single ordinary solve interval",
        stage="prepare",
        field=field,
    )


def _scope(facts, values, supplied, axis):
    if values["filing_status"] != "Single":
        _reject("filing_status")
    if values["standard_or_itemized"] not in ("Auto", "Standard"):
        _reject("standard_or_itemized")
    for name in ("household", "itemized", "gains", "investment_eic", "retirement"):
        if getattr(facts, name) is not None:
            _reject("facts." + name)
    if facts.ordinary is None:
        _reject("facts.ordinary")
    if values["filer_claimable_as_dependent"]:
        _reject("filer_claimable_as_dependent")
    if _cents("primary_box5", facts.owners.primary_box5) != _cents(
        "w2_income", values["w2_income"]
    ):
        _reject("primary_box5")
    if facts.business is not None:
        if not isinstance(facts.business, BusinessPolicy):
            _reject("facts.business")
        if facts.business.spouse_business:
            _reject("spouse_business")
        if "qbi_is_sstb" not in supplied or values["qbi_is_sstb"] is None:
            _reject("qbi_is_sstb")
        _cents("self_employment_income", values["self_employment_income"])
    elif axis == "self_employment_income":
        _reject("facts.business")


def _setup(loaded, facts, args, axis, output, target, max_trials):
    axes = {
        "w2_income": "wages_First",
        "taxable_interest": "us_schedule_b_L1",
        "self_employment_income": "us_schedule_1_FirstBusiness",
    }
    if axis not in axes:
        _reject("for_input")
    if output not in (
        "total_tax",
        "federal_total_tax",
        "federal_adjusted_gross_income",
    ):
        _reject("output")
    if type(max_trials) is not int or not 1 <= max_trials <= 128:
        _reject("max_trials")
    _, target = _parse_amount(target, field="target_tax")
    bound = SCALAR.bind(**args)
    supplied = frozenset(bound.arguments)
    bound.apply_defaults()
    values = bound.arguments
    groups = (
        facts if isinstance(facts, CombinedFacts) else CombinedFacts.from_legacy(facts)
    )
    _scope(groups, values, supplied, axis)
    routes = PrivateRoutes(loaded, {2026: frozenset({None})})
    prepared = routes.prepare_scalar(groups, values, supplied)
    _evaluate_prepared(loaded, prepared)
    runtime = loaded.graph.runtime(_filing_status_to_runtime(prepared.filing_status))
    for name, value in prepared.node_inputs.items():
        runtime.set(name, value)
    coverage = loaded.coverage
    lower = 0
    if axis == "w2_income":
        lower = sum(
            _cents(k, values[k]) for k in ("qualified_tips", "qualified_overtime")
        )
    request = dict(
        axis=coverage["input_nodes"][axes[axis]],
        output="us_1040_L11a_agi"
        if output == "federal_adjusted_gross_income"
        else coverage["output"]["node"],
        # Same contract as GraphBackend._exact_solve. A JSON number would
        # introduce another binary64 conversion before exact subtraction.
        target=_wire_ratio(Fraction(repr(target))),
        lower=lower / 100,
        guards=[k for k in coverage["require_zero"] if k not in prepared.allow_nonzero],
        max_trials=max_trials,
    )
    return groups, runtime, request


def _at(groups, args, axis, value):
    if axis == "w2_income":
        groups = replace(groups, owners=replace(groups.owners, primary_box5=value))
    return groups, args | {axis: value}


def _ratio(cell):
    return Fraction(int(cell["n"]), int(cell["d"]))


def solve_2026(
    loaded,
    facts,
    /,
    *,
    target_tax,
    for_input="w2_income",
    output="total_tax",
    on_step="raise",
    max_trials=128,
    **args,
):
    """Use the native search, then independently prepare every returned point."""
    if on_step not in ("raise", "closer"):
        _reject("on_step")
    groups, runtime, request = _setup(
        loaded, facts, args, for_input, output, target_tax, max_trials
    )
    reply = json.loads(runtime._solve_2026(json.dumps(request, allow_nan=False)))
    points = []
    target = _ratio(request["target"])
    for raw in reply["points"]:
        x = _ratio(raw["coordinate"])
        residual = _ratio(raw["residual"])
        if (100 * x).denominator != 1:
            raise DevelopmentRefusalError(
                "Off-grid trial", stage="replay", field=for_input
            )
        group, row = _at(groups, args, for_input, float(x))
        actual = getattr(result_2026(loaded, group, **row), output)
        if not math.isfinite(actual) or actual != float(target + residual):
            raise DevelopmentRefusalError(
                "Replay mismatch", stage="replay", field=output
            )
        points.append(CentPoint(float(x), residual))
    if len(points) == 1:
        if abs(points[0].residual) > SOLVE_TOLERANCE:
            raise DevelopmentRefusalError("Invalid hit", stage="replay", field=output)
        return CentSolve(points[0], (), reply["trials"], reply["work"])
    low, high = points
    if (
        _cents(for_input, high.value) - _cents(for_input, low.value) != 1
        or low.residual * high.residual >= 0
        or min(abs(low.residual), abs(high.residual)) <= SOLVE_TOLERANCE
    ):
        raise DevelopmentRefusalError("Invalid bracket", stage="replay", field=output)
    if on_step == "raise":
        raise DevelopmentRefusalError(
            "Target skipped between adjacent cents", stage="solve", field=for_input
        )
    nearer = min(points, key=lambda p: abs(p.residual))
    return CentSolve(nearer, tuple(points), reply["trials"], reply["work"])

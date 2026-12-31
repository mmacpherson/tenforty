"""Whole-cent inverse search using only public 2026 returns."""

import math
import warnings
from dataclasses import dataclass
from fractions import Fraction

from ..errors import GraphInputError, GraphSolverError
from ..models import (
    Assumption,
    InterpretedTaxReturn,
    ProvisionalSolveResult,
    ProvisionalSolveWarning,
    SolveResult,
    UnsupportedReturnError,
)
from ..solve_tolerance import SOLVE_TOLERANCE
from .preparation import _AMOUNTS, _BUSINESS_LIMIT_INPUTS, _GAINS, _RETIREMENT

_LIMIT = 128  # Includes up to two fresh replays.
_CEILING = 2**21 * 100
_AXES = sorted(
    {
        *_AMOUNTS,
        *_GAINS,
        *_RETIREMENT,
        *_BUSINESS_LIMIT_INPUTS,
        "w2_income",
        "self_employment_income",
        "filer_self_employment_income",
        "spouse_self_employment_income",
        "filer_social_security_wages",
        "spouse_social_security_wages",
        "state_and_local_taxes",
        "itemized_deductions",
    }
)
_OUTPUTS = sorted(
    name
    for name in InterpretedTaxReturn.model_fields
    if name == "total_tax"
    or (name.startswith("federal_") and not name.endswith("_rate"))
)
GUIDANCE = (
    "Provisional 2026 solve under draft IRS instructions. Federal only or AK, FL, NV, SD, TN, TX, WA, WY. "
    "Vary one federal dollar input, holding other arguments fixed, for total_tax or a determined federal dollar field or bracket. "
    "Try the supplied cent first, then sample $0 through $2,097,152 within input constraints and bisect the first sampled crossing. If none appears, refine both sides of sampled peaks and troughs nearest the target. "
    "For a hit within 0.000001, seek the lower edge of the same flat output on the sampled branch. Credits can make tax fall and other solutions may exist. "
    "Use on_step='closer' for the nearer output (lower income on ties). Below $100,000 of taxable income the Tax Table often skips targets. The default raises bracket_exhausted with both neighbours. "
    "Refused probes have no sign. Search each admissible side separately, up to 128 evaluations including replay. If no answer is found, report the first refusal. Use with_assumptions=True for records."
)


@dataclass(frozen=True)
class _Point:
    cents: int
    output: float
    residual: Fraction
    records: tuple[Assumption, ...]

    @property
    def pair(self):
        return self.cents / 100, self.output


def _bounds(axis, facts):
    def cents(field):
        from .projection import _native_scalar

        raw = _native_scalar(facts.get(field))
        amount = Fraction(str(0 if raw is None else raw)) * 100
        if amount.denominator != 1:
            raise ValueError(f"{field} must be in whole cents")
        return int(amount)

    low, high = 0, _CEILING
    parts = ("collectibles_gain", "unrecaptured_section_1250_gain")
    if axis == "w2_income":
        low = cents("qualified_tips") + cents("qualified_overtime")
    elif axis in ("qualified_tips", "qualified_overtime"):
        other = "qualified_overtime" if axis == "qualified_tips" else "qualified_tips"
        high = cents("w2_income") - cents(other)
    elif axis == "long_term_capital_gains":
        low = sum(map(cents, parts))
    elif axis in parts:
        other = next(name for name in parts if name != axis)
        high = (
            0
            if cents("short_term_capital_gains") < 0
            else max(0, cents("long_term_capital_gains") - cents(other))
        )
    elif axis in ("ira_distributions", "pensions"):
        low = cents("taxable_" + axis)
    elif axis in ("taxable_ira_distributions", "taxable_pensions"):
        high = cents(axis.removeprefix("taxable_"))
    low, high = max(0, low), min(_CEILING, high)
    if low > high:
        raise GraphInputError(
            f"No valid search interval for {axis}",
            code="invalid_axis",
            stage="prepare",
            details={"input": axis},
        )
    return low, high, cents(axis)


def _fixed_refusal(error, axis, facts):
    """Only short-circuit conditions independent of the coordinate."""
    field = error.identifier
    if error.code == "state_year_unavailable":
        return True
    if field in {"eitc_eligible", "num_eitc_children", "spouse_claimable_as_dependent"}:
        return True
    if field == "filer_claimable_as_dependent":
        return facts.get("filing_status") in {
            "Married/Joint",
            "Widow(er)",
        } or axis not in {
            "taxable_interest",
            "ordinary_dividends",
            "qualified_dividends",
            "rental_income",
            "short_term_capital_gains",
            "long_term_capital_gains",
            "taxable_pensions",
            "taxable_ira_distributions",
            "unemployment_compensation",
        }
    if facts.get("filer_claimable_as_dependent") and field in {
        "schedule_1_income",
        "social_security_benefits",
        "incentive_stock_option_gains",
    }:
        return axis != field
    if field == "lived_with_spouse" and facts.get("social_security_benefits"):
        return axis != "social_security_benefits"
    if (
        field in {"qualified_tips", "qualified_overtime"}
        and error.code == "federal_pending_guidance"
    ):
        return field != axis
    if error.code == "federal_missing_fact":
        if field in {"taxable_pensions", "taxable_ira_distributions"}:
            return field.removeprefix("taxable_") != axis
        if field in {"pensions", "ira_distributions"}:
            return "taxable_" + field != axis
        if field in {"filer_social_security_wages", "spouse_social_security_wages"}:
            return axis != "w2_income"
        if field in {"filer_self_employment_income", "spouse_self_employment_income"}:
            return field != axis
    return False


def _search(evaluate, low, high, seed):
    """Approach an unavailable endpoint from the valid side without assuming a sign.

    If a midpoint refuses, the two resulting intervals are independent.
    Neither a hit nor a step can be inferred across the missing region.
    """
    probes = {}

    def sample(cents):
        point = evaluate(cents)
        probes[cents] = point
        return point

    def interval(lo, left, hi, right):
        if left is None and right is None:
            return None
        if left and right:
            if left.residual * right.residual >= 0:
                return None
            if hi - lo == 1:
                return left, right
        if hi - lo <= 1:
            return None
        mid = (lo + hi) // 2
        point = sample(mid)
        if point and abs(point.residual) <= SOLVE_TOLERANCE:
            return (point,)
        return interval(lo, left, mid, point) or interval(mid, point, hi, right)

    samples = {low, high, *(100 << k for k in range(10, 22))}
    initial = None
    if low <= seed <= high:
        initial = sample(seed)
        if initial and abs(initial.residual) <= SOLVE_TOLERANCE:
            return (initial,)
        samples.add(seed)
    previous = None
    for cents in sorted(samples):
        if not low <= cents <= high:
            continue
        current = initial if cents == seed else sample(cents)
        if current and abs(current.residual) <= SOLVE_TOLERANCE:
            return (current,)
        if previous:
            found = interval(*previous, cents, current)
            if found:
                return found
        previous = cents, current

    # The same sign at both ends can hide a peak or trough. Refine both
    # sides of the closest local turn, including the edge of a plateau.
    # A refused sample separates runs, just as in the coarse pass.
    while len(probes) <= _LIMIT - 4:
        keys = sorted(probes)
        turns = []
        for lo, mid, hi in zip(keys, keys[1:], keys[2:], strict=False):
            left, center, right = probes[lo], probes[mid], probes[hi]
            if not (left and center and right) or hi - lo == 2:
                continue
            distance = abs(center.residual)
            a, b = abs(left.residual), abs(right.residual)
            if distance <= min(a, b) and distance < max(a, b):
                turns.append((distance, lo, mid, hi))
        if not turns:
            break
        _, lo, mid, hi = min(turns)
        for start, end in ((lo, mid), (mid, hi)):
            if end - start < 2:
                continue
            pivot = (start + end) // 2
            point = sample(pivot)
            if point and abs(point.residual) <= SOLVE_TOLERANCE:
                return (point,)
            found = interval(start, probes[start], pivot, point) or interval(
                pivot, point, end, probes[end]
            )
            if found:
                return found
    return None


class _BudgetReached(Exception):
    """Reserve two calls for replay even when there are many gaps."""


def solve(
    evaluate_return,
    target_tax,
    *,
    for_input="w2_income",
    output="total_tax",
    on_step="raise",
    with_assumptions=False,
    **facts,
):
    """Replay candidates using the same public argument omissions as every trial."""
    axis = for_input
    for field, value, valid in (
        ("for_input", axis, _AXES),
        ("output", output, _OUTPUTS),
        ("on_step", on_step, ("raise", "closer")),
    ):
        if value not in valid:
            raise GraphInputError(
                f"Unsupported 2026 {field} {value!r}",
                code="invalid_axis" if field == "for_input" else "invalid_config",
                stage="prepare",
                details={
                    "input": str(value) if field == "for_input" else field,
                    field: str(value),
                },
            )
    if type(with_assumptions) is not bool:
        raise TypeError("with_assumptions must be a boolean")
    target = float(target_tax)
    if not math.isfinite(target):
        raise GraphInputError(
            "target_tax must be finite",
            code="nonfinite_input",
            stage="prepare",
            details={"input": "target_tax"},
        )
    goal = Fraction(str(target))
    low, high, seed = _bounds(axis, facts)
    details = {
        "input": axis,
        "output": output,
        "target": target if abs(target) < 2**53 else repr(target),
        "range": [low / 100, high / 100],
        "sampled": [],
        "limit": _LIMIT,
        "refusals": [],
    }

    def evaluate(cents):
        value = cents / 100
        details["sampled"].append(value)
        try:
            result = evaluate_return(**(facts | {axis: value}))
            amount = getattr(result, output)
            if amount is None:
                key = next(
                    (
                        k
                        for k in ("eitc_eligible", "num_eitc_children")
                        if facts.get(k) is None
                    ),
                    None,
                )
                if not key:
                    key = next(
                        (
                            r.input_path
                            for r in result.assumptions
                            if r.id == "federal.schedule_eic.separate_parent"
                            and r.value == "undetermined"
                        ),
                        None,
                    )
                raise UnsupportedReturnError(
                    f"Pass {key} to determine {output}"
                    if key
                    else f"{output} cannot be determined with unclassified Schedule 1 earnings",
                    code="federal_missing_fact" if key else "federal_out_of_scope",
                    identifier=key or "schedule_1_income",
                )
        except UnsupportedReturnError as exc:
            raise type(exc)(
                f"{exc} (trial {axis}={value:.2f})",
                code=exc.code,
                identifier=exc.identifier,
                details={**exc.details, "axis": axis, "trial_income": value},
            ) from exc
        return _Point(cents, amount, Fraction(str(amount)) - goal, result.assumptions)

    first_error = None

    def probe(cents):
        nonlocal first_error
        if len(details["sampled"]) >= _LIMIT - 2:
            raise _BudgetReached
        try:
            return evaluate(cents)
        except UnsupportedReturnError as exc:
            details["refusals"].append(
                dict(
                    axis=axis,
                    income=cents / 100,
                    code=exc.code,
                    identifier=exc.identifier,
                )
            )
            if _fixed_refusal(exc, axis, facts):
                exc.details.update(details)
                raise
            if first_error is None:
                first_error = exc
            return None

    try:
        found = _search(probe, low, high, seed)
        reason = f"No crossing found in sampled {axis} values from {low / 100} to {high / 100}. Other inputs may hit the target."
        code = "no_bracket"
    except _BudgetReached:
        found = None
        reason = f"Search stopped at the {_LIMIT}-evaluation budget including two calls reserved for replay."
        code = "iteration_limit"
    if not found:
        if first_error is not None:
            raise type(first_error)(
                f"{first_error} {reason} Resolving this refusal may allow an answer.",
                code=first_error.code,
                identifier=first_error.identifier,
                details={**details, **first_error.details},
            ) from first_error
        raise GraphSolverError(reason, code=code, stage="solve", details=details)
    if len(found) == 1:
        # A refused trial bounds this segment, just like a different output.
        # Preserve the first verified hit if the search exhausts its budget.
        (hit,) = found
        lower = low - 1
        stride = 1
        while hit.cents - lower > 1 and len(details["sampled"]) < _LIMIT - 2:
            position = (
                max(low, hit.cents - stride)
                if lower == low - 1
                else (lower + hit.cents) // 2
            )
            trial = probe(position)
            if trial is None or trial.output != hit.output:
                lower = position
            else:
                hit = trial
                stride *= 2
        found = (hit,)
    ends = tuple(evaluate(p.cents) for p in found)
    if ends != found:
        raise GraphSolverError(
            "Fresh public evaluation disagreed with the search",
            code="replay_mismatch",
            stage="replay",
            details=details,
        )
    best = min(ends, key=lambda p: abs(p.residual))
    step = tuple(p.pair for p in ends) if len(ends) == 2 else None
    if step and on_step == "raise":
        details["neighbours"] = [
            {
                "input": p.pair[0],
                "output": p.output if abs(p.output) < 2**53 else repr(p.output),
                "assumptions": [r.model_dump() for r in p.records],
            }
            for p in ends
        ]
        raise GraphSolverError(
            f"Pass on_step='closer' for the nearer result. The Tax Table often skips targets below $100,000 of taxable income. {output} skips {target} between {axis} {step[0][0]:.2f} ({step[0][1]}) and {step[1][0]:.2f} ({step[1][1]}). Another input may hit it.",
            code="bracket_exhausted",
            stage="solve",
            details=details,
        )
    fields = dict(
        value=best.pair[0],
        output_value=best.output,
        target=target,
        residual=float(best.residual),
        hit=step is None,
        step=step,
    )
    if with_assumptions:
        return ProvisionalSolveResult(
            **fields,
            assumptions=best.records,
            step_assumptions=tuple(p.records for p in ends) if step else None,
            axis=axis,
            output=output,
            search_range=(low / 100, high / 100),
            sampled=tuple(details["sampled"]),
            guidance=GUIDANCE,
            refusals=tuple(details["refusals"]),
        )
    note = ""
    if details["refusals"]:
        note = f" {len(details['refusals'])} probes were refused. Those regions may contain other solutions."
    warnings.warn(GUIDANCE + note, ProvisionalSolveWarning, stacklevel=3)
    return SolveResult(**fields) if on_step == "closer" else best.pair[0]

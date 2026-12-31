"""Regional input-by-output gradient matrix (tenforty-g79).

The graph backend exposes derivatives for every natural income input, not just
the headline wage-to-total-tax rate. Exercise that full contract across regions
where different pieces of tax law are active: Social Security and Medicare wage
bases, NIIT and AMT thresholds, preferential capital-gain bands, the capital-loss
limit, QBI, and a state return.

The graph invariant compares autodiff with its own evaluation path. The bounded
OTS oracle then compares the same matrix across independent implementations,
apart from OTS's already-recorded missing QBI deduction. Both comparisons are
kink-aware: a central difference is an honest derivative oracle only where its
forward and backward slopes agree. Where the Tax Table prices Form 1040 line 16
the reported tax is a staircase, so the graph oracle there is the finite
difference of the formula-priced planning twin frozen at the base return's row
midpoints (tests/fixtures/planning_twin.py): the schedule rate at the midpoint,
composed through the rest of the return by point evaluation alone.
"""

import pytest
from hypothesis import assume, given, settings
from hypothesis import strategies as st

from tenforty import state_facts
from tenforty.backends import GraphBackend
from tenforty.models import TaxReturnInput
from tests.fixtures.ots_reference import evaluate_return

from .fixtures.planning_twin import linear_path_slope


def _graph_backend_available() -> bool:
    try:
        return GraphBackend().is_available()
    except ImportError:
        return False


skip_if_graph_unavailable = pytest.mark.skipif(
    not _graph_backend_available(),
    reason="Graph backend required for gradient matrix",
)

INCOME_NATURALS = (
    "w2_income",
    "self_employment_income",
    "taxable_interest",
    "qualified_dividends",
    "ordinary_dividends",
    "long_term_capital_gains",
    "short_term_capital_gains",
    "schedule_1_income",
    "rental_income",
    "incentive_stock_option_gains",
)

OUTPUTS = (
    "total_tax",
    "federal_total_tax",
    "federal_amt",
    "federal_niit",
    "federal_se_tax",
    "federal_additional_medicare_tax",
    "state_total_tax",
)

REGIONS = {
    "ordinary-bracket": {"w2_income": 47_160.0},
    "social-security-coupling": {
        "w2_income": 130_000.0,
        "self_employment_income": 72_954.0,
    },
    "additional-medicare-threshold": {
        "w2_income": 200_000.0,
        "self_employment_income": 11.0,
    },
    "niit-threshold": {
        "w2_income": 190_000.0,
        "taxable_interest": 10_000.0,
    },
    "amt": {
        "w2_income": 250_000.0,
        "incentive_stock_option_gains": 200_000.0,
    },
    "ltcg-zero-rate-edge": {
        "w2_income": 60_000.0,
        "long_term_capital_gains": 875.0,
    },
    "ltcg-high-rate": {
        "w2_income": 500_000.0,
        "long_term_capital_gains": 100_000.0,
    },
    "capital-loss-limit": {
        "w2_income": 100_000.0,
        "long_term_capital_gains": -4_000.0,
    },
    "investment-surtax": {
        "w2_income": 250_000.0,
        "taxable_interest": 80_000.0,
        "qualified_dividends": 20_000.0,
        "ordinary_dividends": 40_000.0,
        "long_term_capital_gains": 50_000.0,
        "short_term_capital_gains": 30_000.0,
        "rental_income": 20_000.0,
    },
    "qbi": {
        "self_employment_income": 100_000.0,
        "rental_income": 50_000.0,
        "long_term_capital_gains": 60_000.0,
    },
}

# California's own AMT (Schedule P) is not computed, so a CA return with
# incentive stock option gains needs Form 540 line 61. These cells test the
# federal wiring and the CA regular tax, so line 61 is supplied as 0 on graph
# calls; OTS computes no California AMT either and takes no state facts.
# Graph CA also needs the California-taxable part of schedule_1_income. It is
# held at 0 (all of it exempt, as unemployment or a state tax refund would be),
# so on graph CA tax does not move with schedule_1_income; OTS taxes all of it.
_GRAPH_FACTS = state_facts.CA(alternative_minimum_tax=0, taxable_other_income=0)
_BASE_CASE = {
    "year": 2024,
    "state": "CA",
    "filing_status": "Single",
    "state_facts": _GRAPH_FACTS,
}
_GRAPH_STEP = 1.0
_OTS_STEP = 100.0
_GRAPH_TOLERANCE = 1e-4
_OTS_TOLERANCE = 0.03
_SIGNED_INCOMES = {"long_term_capital_gains", "short_term_capital_gains"}
_NONNEGATIVE_INPUTS = frozenset(
    name
    for name, field in TaxReturnInput.model_fields.items()
    if any(getattr(rule, "ge", None) == 0 for rule in field.metadata)
) | {"incentive_stock_option_gains"}


def _case(region: str) -> dict[str, float | int | str]:
    return {"qbi_is_sstb": False, **_BASE_CASE, **REGIONS[region]}


def _probed_case(region: str, wrt: str, step: float) -> dict[str, float | int | str]:
    """Return the region's case with a nonnegative input at least one step above 0.

    A two-sided slope at 0 would probe a negative amount the model refuses, so
    such an input (wages or the ISO adjustment) is differentiated one step inside its domain.
    """
    case = _case(region)
    if wrt in _NONNEGATIVE_INPUTS:
        case[wrt] = max(float(case.get(wrt, 0.0)), step)
    return case


def _output_at(
    backend: str,
    case: dict[str, float | int | str],
    wrt: str,
    output: str,
    delta: float,
) -> float:
    value = float(case.get(wrt, 0.0)) + delta
    probe = {**case, wrt: value}
    if backend == "ots":
        probe.pop("state_facts", None)
    result = evaluate_return(backend=backend, **probe, allow_unvalidated=True)
    return float(getattr(result, output))


def _slopes(
    backend: str,
    case: dict[str, float | int | str],
    wrt: str,
    output: str,
    step: float,
) -> tuple[float, float, float]:
    below = _output_at(backend, case, wrt, output, -step)
    center = _output_at(backend, case, wrt, output, 0.0)
    above = _output_at(backend, case, wrt, output, step)
    backward = (center - below) / step
    forward = (above - center) / step
    central = (above - below) / (2.0 * step)
    return backward, forward, central


def _graph_linear_slope(
    case: dict[str, float | int | str], wrt: str, output: str, step: float
) -> float | None:
    """Evaluation-path slope (the planning twin's on the Tax Table).

    None where the path is not linear over ``[x - step, x + step]``; see
    ``linear_path_slope``.
    """

    def evaluate(probe: dict[str, float | int | str]) -> float:
        return float(
            getattr(
                evaluate_return(backend="graph", **probe, allow_unvalidated=True),
                output,
            )
        )

    return linear_path_slope(case, wrt, output, step, evaluate)


def _graph_input(case: dict[str, float | int | str]) -> TaxReturnInput:
    tax_input = TaxReturnInput(**{k: v for k, v in case.items() if k != "state_facts"})
    tax_input._state_facts = _GRAPH_FACTS.model_dump(exclude_none=True)
    return tax_input


def _gradient(case: dict[str, float | int | str], wrt: str, output: str) -> float:
    result = GraphBackend().gradient(
        _graph_input(case), output, wrt, allow_unvalidated=True
    )
    assert result is not None
    return result


def _failure(
    region: str,
    wrt: str,
    output: str,
    actual: float,
    expected: float,
) -> str:
    return f"{region}: d({output})/d({wrt}) = {actual:.8f}, oracle = {expected:.8f}"


@skip_if_graph_unavailable
def test_full_graph_gradient_matrix_matches_evaluation_path():
    """Every locally linear cell agrees with its evaluation-path slope."""
    failures = []
    checked = 0

    for region in REGIONS:
        for wrt in INCOME_NATURALS:
            case = _probed_case(region, wrt, _GRAPH_STEP)
            for output in OUTPUTS:
                right = _graph_linear_slope(case, wrt, output, _GRAPH_STEP)
                if right is None:
                    continue

                checked += 1
                analytical = _gradient(case, wrt, output)
                if analytical != pytest.approx(right, abs=_GRAPH_TOLERANCE):
                    failures.append(_failure(region, wrt, output, analytical, right))

    # 549 since graph CA reads schedule_1_income with its taxable part held
    # at 0: California subtracts a positive amount but keeps a negative one,
    # a real kink at 0 that leaves one more cell nonlinear.
    assert checked >= 549, f"matrix coverage fell unexpectedly: {checked} cells"
    assert not failures, "\n".join(failures)


@skip_if_graph_unavailable
@settings(deadline=None)  # inherit profile count (ci=500, deep=10k, soak=100k)
@given(
    region=st.sampled_from(tuple(REGIONS)),
    wrt=st.sampled_from(INCOME_NATURALS),
    output=st.sampled_from(OUTPUTS),
    offset=st.one_of(
        st.just(0.0),
        st.floats(
            min_value=-500.0,
            max_value=500.0,
            allow_nan=False,
            allow_infinity=False,
        ),
    ),
)
def test_regional_gradient_matrix_around_boundaries(region, wrt, output, offset):
    """Pin scalar wiring and grouped-gradient agreement in composed-smooth cells."""
    case = _case(region)
    value = float(case.get(wrt, 0.0)) + offset
    case[wrt] = value if wrt in _SIGNED_INCOMES else max(0.0, value)
    if wrt in _NONNEGATIVE_INPUTS:
        case[wrt] = max(value, _GRAPH_STEP)
    right = _graph_linear_slope(case, wrt, output, _GRAPH_STEP)
    assume(right is not None)

    analytical = _gradient(case, wrt, output)
    vector = GraphBackend().gradients(
        _graph_input(case), output, allow_unvalidated=True
    )
    assert vector is not None
    assert vector[wrt] == pytest.approx(analytical, abs=1e-12, rel=0.0), _failure(
        region, wrt, output, vector[wrt], analytical
    )
    assert analytical == pytest.approx(right, abs=_GRAPH_TOLERANCE), _failure(
        region, wrt, output, analytical, right
    )


def _known_ots_qbi_gap(
    case: dict[str, float | int | str], wrt: str, output: str
) -> bool:
    return (
        wrt == "self_employment_income"
        and float(case.get("self_employment_income", 0.0)) > 0.0
        and output in {"total_tax", "federal_total_tax"}
    )


def _ca_other_income_reading(wrt: str, output: str) -> bool:
    """Cells where graph CA exempts schedule_1_income and OTS taxes it.

    The graph holds state_facts.CA.taxable_other_income at 0, so the state
    part of these slopes is 0 on graph and the CA marginal rate on OTS. The
    federal cells for the same input are still compared.
    tests/ca_540_graph_test.py pins the graph reading with the fact supplied.
    """
    return wrt == "schedule_1_income" and output in {"total_tax", "state_total_tax"}


@skip_if_graph_unavailable
@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_full_gradient_matrix_agrees_with_bounded_ots_oracle():
    """Graph derivatives agree with OTS finite differences outside known gaps.

    OTS rounds several outputs to dollars, so a $100 step and three percentage
    points of slope tolerance distinguish real wiring failures from quantization.
    Cells where OTS omits the QBI deduction are excluded by the existing F3
    known-defect contract in ``known_defects_test.py``.
    """
    failures = []
    checked = 0

    for region in REGIONS:
        for wrt in INCOME_NATURALS:
            case = _probed_case(region, wrt, _OTS_STEP)
            for output in OUTPUTS:
                if _known_ots_qbi_gap(case, wrt, output) or _ca_other_income_reading(
                    wrt, output
                ):
                    continue

                graph_backward, graph_forward, _ = _slopes(
                    "graph", case, wrt, output, _OTS_STEP
                )
                ots_backward, ots_forward, ots_central = _slopes(
                    "ots", case, wrt, output, _OTS_STEP
                )
                if (
                    abs(graph_forward - graph_backward) >= _GRAPH_TOLERANCE
                    or abs(ots_forward - ots_backward) >= _OTS_TOLERANCE
                ):
                    continue

                checked += 1
                analytical = _gradient(case, wrt, output)
                if analytical != pytest.approx(ots_central, abs=_OTS_TOLERANCE):
                    failures.append(
                        _failure(region, wrt, output, analytical, ots_central)
                    )

    assert checked >= 500, f"OTS matrix coverage fell unexpectedly: {checked} cells"
    assert not failures, "\n".join(failures)

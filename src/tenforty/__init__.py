"""print(tf.guide(year=2025, state="OH"))
print(tf.check(year=2025, state="OH", w2_income=60_000))
print(tf.evaluate_return(year=2025, state="OH", w2_income=60_000))

Use import tenforty as tf. Replace the example year and state with yours.
Print tf.guide() for coverage. Read the omissions before relying on a number.
Use tf.guide(2025, "OH").field("retirement_income") for one field, or
.full() for the complete checklist. Supply state inputs via tf.state_facts.

Estimates cover US citizens and resident aliens all year and full-year state
residents. Form 1040-NR, dual-status and part-year returns are outside scope.
The default year is 2025. Every 2026 estimate is provisional.
"""  # noqa: D205, D400, D415 - open help with runnable Python

from importlib.metadata import version as _version

from . import state_facts
from .checking import CheckResult, Problem, check
from .core import (
    evaluate_return,
    evaluate_returns,
    marginal_rate,
    marginal_rates,
    solve_for_income,
)
from .errors import (
    GraphDirectionalError,
    GraphDomainError,
    GraphInputError,
    GraphResourceError,
    GraphRuntimeError,
    GraphSolverError,
)
from .guides import TaxGuide, guide
from .models import (
    Assumption,
    BackendUnavailableError,
    FederalItemized,
    LegacyItemizedDeductionsWarning,
    MarginalRateResult,
    MarginalRatesResult,
    OTSBackendDeprecationWarning,
    OTSError,
    OTSErrorPolicy,
    OTSInputError,
    OTSParseError,
    ProvisionalRateWarning,
    ProvisionalSolveResult,
    ProvisionalSolveWarning,
    SolveResult,
    UnsupportedInputError,
    UnsupportedReturnError,
)
from .solve_tolerance import SOLVE_TOLERANCE

__version__ = _version("tenforty")

__all__ = [
    "SOLVE_TOLERANCE",
    "Assumption",
    "BackendUnavailableError",
    "CheckResult",
    "FederalItemized",
    "GraphDirectionalError",
    "GraphDomainError",
    "GraphInputError",
    "GraphResourceError",
    "GraphRuntimeError",
    "GraphSolverError",
    "LegacyItemizedDeductionsWarning",
    "MarginalRateResult",
    "MarginalRatesResult",
    "OTSBackendDeprecationWarning",
    "OTSError",
    "OTSErrorPolicy",
    "OTSInputError",
    "OTSParseError",
    "Problem",
    "ProvisionalRateWarning",
    "ProvisionalSolveResult",
    "ProvisionalSolveWarning",
    "SolveResult",
    "TaxGuide",
    "UnsupportedInputError",
    "UnsupportedReturnError",
    "__version__",
    "check",
    "evaluate_return",
    "evaluate_returns",
    "guide",
    "marginal_rate",
    "marginal_rates",
    "solve_for_income",
    "state_facts",
]


def __dir__() -> list[str]:
    """Highlight the entry points. All exported types remain importable."""
    return [
        "__version__",
        "guide",
        "check",
        "evaluate_return",
        "evaluate_returns",
        "marginal_rate",
        "marginal_rates",
        "solve_for_income",
        "state_facts",
        "FederalItemized",
        "TaxGuide",
        "CheckResult",
        "Problem",
        "Assumption",
        "UnsupportedInputError",
        "UnsupportedReturnError",
    ]

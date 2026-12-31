"""Estimate US federal and state income tax and compare scenarios.

Estimates are resident returns: Form 1040 for US citizens and resident
aliens all year, and state returns for full-year residents. Form 1040-NR
and dual-status returns, and part-year resident and nonresident state
returns, are not computed.

Start with the installed checklist. No connection is needed.

    import tenforty as tf
    print(tf.guide())
    print(tf.guide(year=2025))
    print(tf.guide(year=2025, state="IN"))

Use tf.state_facts for state inputs. Run tf.check(...) with the same
arguments as tf.evaluate_return(...) to find problems and assumptions.
See AGENTS_START_HERE.md in the package for a runnable example. See
help(tf.evaluate_return) for a single estimate and help(tf.evaluate_returns)
for comparisons. Review the assumptions returned with each estimate.
"""

from . import state_facts  # noqa: F401
from .checking import CheckResult, Problem, check  # noqa: F401
from .core import (  # noqa: F401
    evaluate_return,
    evaluate_returns,
    marginal_rate,
    marginal_rates,
    solve_for_income,
)
from .errors import (  # noqa: F401
    GraphDirectionalError,
    GraphDomainError,
    GraphInputError,
    GraphResourceError,
    GraphRuntimeError,
    GraphSolverError,
)
from .guides import TaxGuide, guide  # noqa: F401
from .models import (  # noqa: F401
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
from .solve_tolerance import SOLVE_TOLERANCE  # noqa: F401

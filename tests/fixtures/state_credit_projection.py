"""Bind state-specific answers to the common federal calculation."""

from tenforty.federal.policy import SEPARATION_INPUTS
from tenforty.federal.preparation import _refuse
from tenforty.federal.projection import _checked_projection

SEPARATION_FIELDS = frozenset(SEPARATION_INPUTS.values())


def state_credit_projection(federal, residence=None):
    """Pass each federal answer once, including facts held by older state adapters."""
    request = federal.copy()
    for name in SEPARATION_FIELDS:
        answer = (residence or {}).get(name)
        if answer is not None:
            if request.get(name) is not None and request[name] is not answer:
                _refuse(name, "conflicting state and federal answers")
            request[name] = answer
    v, estimate, prepared, _, result = _checked_projection(**request)
    if estimate.route and result.federal_earned_income_credit is None:
        _refuse(
            estimate.missing_eic_fact(v) or "schedule_1_income",
            "needed to determine the federal credit",
        )
    return v, estimate.route, prepared, result

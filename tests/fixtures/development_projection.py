"""Estimate public federal fields from scalar arguments, without household evidence."""

from dataclasses import replace
from decimal import Decimal
from functools import cache

from pydantic import ValidationError

from tests.development_runner import _evaluate_prepared, load_development_year
from tests.fixtures.development_preparation import (
    _GAINS,
    _RETIREMENT,
    SCALAR,
    BusinessPolicy,
    _cents,
    _ordinary,
    _OrdinaryWithScheduleA,
    _refuse,
    _result,
)
from tests.fixtures.development_routing import _validate
from tests.fixtures.projection_policy import RULES, Estimate


@cache
def _year():
    return load_development_year(2026)


def _aggregate_inputs(v, estimate):
    wages = v["w2_income"]
    joint = v["filing_status"] == "Married/Joint"
    spouse = 0
    business = None
    if estimate.business:
        if joint:
            # Only sums of boxes 1 and 5 enter this path. Partition the
            # aggregate to accommodate line 8a, never for owner credits.
            # Canonicalize a sole spouse business into the first slot together
            # with its own covered wages. No payroll-by-owner outputs are read.
            if (
                not v["filer_self_employment_income"]
                and v["spouse_self_employment_income"]
            ):
                for suffix in ("self_employment_income", "social_security_wages"):
                    a, b = "filer_" + suffix, "spouse_" + suffix
                    v[a], v[b] = v[b], v[a]
            spouse = v["spouse_social_security_wages"]
        business = BusinessPolicy({}, bool(v["spouse_self_employment_income"]))
    primary = Decimal(
        f"{_cents('w2_income', wages) - _cents('spouse_social_security_wages', spouse)}e-2"
    )
    facts = _OrdinaryWithScheduleA(
        {},
        primary,
        spouse if joint else None,
        spouse if joint else None,
        preferential=any(v[k] for k in _GAINS),
    )
    return facts, business


def _validate_projection(v):
    if type(v["year"]) is not int or v["year"] != 2026:
        _refuse("year", RULES["route"].treatment)
    for k in ("state", "state_facts", "state_adjustment", "on_error"):
        if v[k] != SCALAR.parameters[k].default:
            _refuse(k, RULES["route"].treatment)
    if v["backend"] not in ("graph", "auto"):
        _refuse("backend", RULES["route"].treatment)
    if type(v["allow_unvalidated"]) is not bool:
        _refuse("allow_unvalidated", "requires a boolean")
    if (
        type(v["spouse_claimable_as_dependent"]) is not bool
        or v["spouse_claimable_as_dependent"]
    ):
        _refuse("spouse_claimable_as_dependent", RULES["claim"].treatment)
    for k in ("num_dependents", "num_ctc_dependents", "num_eitc_children"):
        if v[k] is None and k != "num_dependents":
            continue
        if type(v[k]) is not int or v[k] < 0:
            _refuse(k, "requires a nonnegative integer")
    if type(v["qbi_is_sstb"]) is not bool:
        _refuse("qbi_is_sstb", "requires a boolean")
    if v["eitc_eligible"] is not None and type(v["eitc_eligible"]) is not bool:
        _refuse("eitc_eligible", "requires a boolean or None")
    try:
        _validate(v)
    except ValidationError as exc:
        error = exc.errors()[0]
        key = next(
            (k for k in sorted(v, key=len, reverse=True) if k in error["msg"]), "inputs"
        )
        _refuse((error["loc"] or (key,))[0], error["msg"])
    except ValueError as exc:
        _refuse(
            next(
                (k for k in sorted(v, key=len, reverse=True) if k in str(exc)), "inputs"
            ),
            str(exc),
        )


def project_2026(*args, **kwargs):
    """Bind the real scalar signature before applying the recorded estimate rules."""
    bound = SCALAR.bind(*args, **kwargs)
    supplied = set(bound.arguments)
    bound.apply_defaults()
    v = bound.arguments
    _validate_projection(v)
    estimate = Estimate.resolve(v, supplied)

    facts, business = _aggregate_inputs(v, estimate)
    loaded = _year()
    retirement = (
        {} if any(v[k] is not None and v[k] != 0 for k in _RETIREMENT) else None
    )
    prepared = _ordinary(
        loaded, facts, v, business, retirement=retirement, estimate=estimate
    )
    prepared = replace(
        prepared,
        legacy_itemized=bool(v["itemized_deductions"]),
        check_business_type=estimate.require_type,
        eic_ineligible=estimate.eic is False,
        credit_outputs={
            "L27a": loaded.coverage["investment_eic"]["credit_outputs"]["L27a"]
        }
        if estimate.eic
        else {},
    )
    if business:
        lines = _evaluate_prepared(
            loaded,
            prepared,
            additional_outputs={
                "minimum": "us_form_8995_L16_minimum",
                "limited": "us_form_8995_L15_limited",
            },
        )
        estimate.check_minimum(v, lines)
    result = _result(loaded, prepared)
    return result.model_copy(
        update={"assumptions": result.assumptions + estimate.records(v)}
    )


project_2026.__signature__ = SCALAR
